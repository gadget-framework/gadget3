#include <TMB.hpp>
#include <numeric>

namespace map_extras {
    // at(), but throw (err) if item isn't available
    template<class Type, class KeyType>
    Type at_throw(std::map<KeyType, Type*> map_in, KeyType key_in, std::string err) {
            try {
                return *map_in.at(key_in);
            } catch (const std::out_of_range&) {
                Rf_warning("No value found in g3_param_table %s, ifmissing not specified", err.c_str());
                return NAN;
            }
    }

    // at(), but return def if item isn't available
    template<class Type, class KeyType>
    Type at_def(std::map<KeyType, Type*> map_in, KeyType key_in, Type def) {
            try {
                return *map_in.at(key_in);
            } catch (const std::out_of_range&) {
                return def;
            }
    }
}


#ifndef TYPE_IS_SCALAR
#ifdef TMBAD_FRAMEWORK
#define TYPE_IS_SCALAR(TestT) typename = std::enable_if_t<std::is_same<TestT, int>::value || std::is_same<TestT, double>::value || std::is_same<TestT, TMBad::global::ad_aug>::value>
#endif // TMBAD_FRAMEWORK
#ifdef CPPAD_FRAMEWORK
#define TYPE_IS_SCALAR(TestT) typename = std::enable_if_t<std::is_same<TestT, int>::value || std::is_same<TestT, double>::value || std::is_same<TestT, CppAD::AD<double>>::value || std::is_same<TestT, CppAD::AD<CppAD::AD<double>>>::value || std::is_same<TestT, CppAD::AD<CppAD::AD<CppAD::AD<double>>>>::value>
#endif // CPPAD_FRAMEWORK
#endif // TYPE_IS_SCALAR

// Scalar templates
template<typename T, typename LimitT, TYPE_IS_SCALAR(T), TYPE_IS_SCALAR(LimitT)>
T dif_pmax(T a, LimitT b, double scale) {
    return logspace_add(a * scale, (T)b * scale) / scale;
}
// templates for vector<Type>s & Eigen derived vectors
template<typename LimitT, typename Derived, TYPE_IS_SCALAR(LimitT)>
vector<typename Derived::value_type> dif_pmax(const Eigen::DenseBase<Derived>& a, LimitT b, double scale) {
    vector<typename Derived::value_type> out(a.size());
    for(int i = 0; i < a.size(); i++) out[i] = logspace_add(a[i] * scale, (typename Derived::value_type)b * scale) / scale;
    return out;
}
template<typename LimitT, typename Derived>
vector<typename Derived::value_type> dif_pmax(const Eigen::DenseBase<Derived>& a, const Eigen::DenseBase<LimitT>& b, double scale) {
    assert(a.size() % b.size() == 0);

    vector<typename Derived::value_type> out(a.size());
    for(int i = 0; i < a.size(); i++) out[i] = logspace_add(a[i] * scale, (typename Derived::value_type)(b[i % b.size()]) * scale) / scale;
    return out;
}
// Templates for Eigen derived arrays
template<typename LimitT, typename Derived, TYPE_IS_SCALAR(LimitT)>
array<typename Derived::value_type> dif_pmax(const Eigen::Map<Eigen::DenseBase<Derived>>& a, LimitT b, double scale) {
    array<typename Derived::value_type> out(a.size());
    for(int i = 0; i < a.size(); i++) out[i] = logspace_add(a[i] * scale, (typename Derived::value_type)b * scale) / scale;
    return out;
}
template<typename LimitT, typename Derived>
array<typename Derived::value_type> dif_pmax(const Eigen::Map<Eigen::DenseBase<Derived>>& a, const Eigen::DenseBase<LimitT>& b, double scale) {
    assert(a.size() % b.size() == 0);

    array<typename Derived::value_type> out(a.size());
    for(int i = 0; i < a.size(); i++) out[i] = logspace_add(a[i] * scale, (typename Derived::value_type)(b[i % b.size()]) * scale) / scale;
    return out;
}
template<typename X>
auto avoid_zero(X a) {
    return dif_pmax(a, 0.0, 1e3);
}
// Scalar templates
template<typename T, TYPE_IS_SCALAR(T)>
T avoid_zero_div(T a) {
    return CppAD::CondExpEq(a, (T)0.0, (T)1.0, a);
}
// templates for vector<Type>s & Eigen derived vectors
template<typename Derived>
vector<typename Derived::value_type> avoid_zero_div(const Eigen::DenseBase<Derived>& a) {
    typedef typename Derived::value_type T;
    vector<T> out(a.size());
    for(int i = 0; i < a.size(); i++) out[i] = CppAD::CondExpEq(a[i], (T)0.0, (T)1.0, (T)a[i]);
    return out;
}
// Templates for Eigen derived arrays
template<typename Derived>
array<typename Derived::value_type> avoid_zero_div(const Eigen::Map<Eigen::DenseBase<Derived>>& a) {
    typedef typename Derived::value_type T;
    array<T> out(a.size());
    for(int i = 0; i < a.size(); i++) out[i] = CppAD::CondExpEq(a[i], (T)0.0, (T)1.0, (T)a[i]);
    return out;
}
template<typename X>
auto avoid_zero_log(X a) {
    return dif_pmax(a, 0.0, 1e10);
}
template<typename T, typename DefT> T intlookup_getdefault(std::map<int, T> lookup, int key, DefT def) {
            return lookup.count(key) > 0 ? lookup[key] : (T)def;
        }
template<typename X, typename Y>
auto dif_pmin(X a, Y b, double scale) {
    return dif_pmax(a, b, -scale);
}
template<typename T, TYPE_IS_SCALAR(T)>
array<T> g3a_grow_vec_rotate(T vec, int a) {
    array<T> out(1, a);
    // NB: Treat scalar as a 1x vector (for dynlen)
    out.setConstant(vec);
    return out;
}
template<typename T>
array<typename T::value_type> g3a_grow_vec_rotate(const Eigen::DenseBase<T>& vec, int a) {
    array<typename T::value_type> out(vec.size(), a);
    for (int i = 0 ; i < vec.size(); i++) {
        for (int j = 0 ; j < a; j++) {
            out(i, j) = vec(j + i < vec.size() ? j + i : vec.size() - 1);
        }
    }
    return out;
}
template<typename T, TYPE_IS_SCALAR(T)>
array<T> g3a_grow_vec_extrude(T vec, int a) {
    array<T> out(1, a);
    // NB: Treat scalar as a 1x vector (for dynlen)
    out.setConstant(vec);
    return out;
}
template<typename T>
array<typename T::value_type> g3a_grow_vec_extrude(const Eigen::DenseBase<T>& vec, int a) {
    array<typename T::value_type> out(vec.size(), a);
    out = vec.replicate(a, 1);
    return out;
}
template<typename X, typename Y, typename Z>
auto dif_pminmax(X a, Y lower, Z upper, double scale) {
    auto out = dif_pmax(a, upper, -scale);
    out = dif_pmax(out, lower, scale);
    return out;
}
template<typename T, TYPE_IS_SCALAR(T)>
T ratio_add_pop(T orig_vec, T orig_amount, T new_vec, T new_amount) {
    T total = orig_amount + new_amount;
    return CppAD::CondExpEq(total, (T)0.0, orig_vec, (orig_vec * orig_amount + new_vec * new_amount) / avoid_zero_div(total));
}
template<typename T, TYPE_IS_SCALAR(T)>
array<T> ratio_add_pop(array<T> orig_vec, array<T> orig_amount, array<T> new_vec, array<T> new_amount) {
    array<T> total = orig_amount + new_amount;
    array<T> out = (orig_vec * orig_amount + new_vec * new_amount) / avoid_zero_div(total);
    for (int i = 0; i < out.size(); i++) out(i) = CppAD::CondExpEq(total(i), (T)0.0, (T)orig_vec(i), (T)out(i));
    return out;
}
template<typename T, TYPE_IS_SCALAR(T), typename NVT, typename NAT>
array<T> ratio_add_pop(array<T> orig_vec, array<T> orig_amount, NVT new_vec, NAT new_amount) {
    vector<T> new_amount2 = new_amount; // NB: Force to vector so we dont try to repeatedly use an Eigen derived vector
    array<T> total = orig_amount + new_amount2;
    array<T> out = (orig_vec * orig_amount + new_vec * new_amount2) / avoid_zero_div(total);
    for (int i = 0; i < out.size(); i++) out(i) = CppAD::CondExpEq(total(i), (T)0.0, (T)orig_vec(i), (T)out(i));
    return out;
}
/*
template<typename T, TYPE_IS_SCALAR(T)>
vector<T> ratio_add_pop(vector<T> orig_vec, vector<T> orig_amount, vector<T> new_vec, vector<T> new_amount) {
    return (orig_vec * orig_amount + new_vec * new_amount) / avoid_zero_div(orig_amount + new_amount);
}*/
template<typename T> std::map<int, T> intlookup_zip(vector<int> keys, vector<T> values) {
            std::map<int, T> lookup = {};

            assert(keys.size() == values.size());
            for (size_t i = 0; i < keys.size(); ++i) {
                lookup[keys[i]] = values[i];
            }
            return lookup;
        }

template<class Type>
Type objective_function<Type>::operator() () {
    DATA_SCALAR(reporting_enabled); DATA_UPDATE(reporting_enabled);
    PARAMETER(retro_years);
    PARAMETER(fish_imm__Linf);
    PARAMETER(fish_imm__K);
    PARAMETER(fish_imm__t0);
    PARAMETER(fish_imm__lencv);
    PARAMETER(fish_imm__init__scalar);
    PARAMETER(fish_imm__init__1);
    PARAMETER(fish_imm__init__2);
    PARAMETER(fish_imm__init__3);
    PARAMETER(fish_imm__init__4);
    PARAMETER(fish_imm__init__5);
    std::map<std::tuple<int>, Type*> pt__fish_imm__init = {{std::make_tuple(1), &fish_imm__init__1}, {std::make_tuple(2), &fish_imm__init__2}, {std::make_tuple(3), &fish_imm__init__3}, {std::make_tuple(4), &fish_imm__init__4}, {std::make_tuple(5), &fish_imm__init__5}};
    PARAMETER(fish_imm__M__1);
    PARAMETER(fish_imm__M__2);
    PARAMETER(fish_imm__M__3);
    PARAMETER(fish_imm__M__4);
    PARAMETER(fish_imm__M__5);
    std::map<std::tuple<int>, Type*> pt__fish_imm__M = {{std::make_tuple(1), &fish_imm__M__1}, {std::make_tuple(2), &fish_imm__M__2}, {std::make_tuple(3), &fish_imm__M__3}, {std::make_tuple(4), &fish_imm__M__4}, {std::make_tuple(5), &fish_imm__M__5}};
    PARAMETER(init__F);
    PARAMETER(recage);
    PARAMETER(fish_imm__walpha);
    PARAMETER(fish_imm__wbeta);
    PARAMETER(fish_mat__Linf);
    PARAMETER(fish_mat__K);
    PARAMETER(fish_mat__t0);
    PARAMETER(fish_mat__lencv);
    PARAMETER(fish_mat__init__scalar);
    PARAMETER(fish_mat__init__3);
    PARAMETER(fish_mat__init__4);
    PARAMETER(fish_mat__init__5);
    PARAMETER(fish_mat__init__6);
    PARAMETER(fish_mat__init__7);
    PARAMETER(fish_mat__init__8);
    PARAMETER(fish_mat__init__9);
    PARAMETER(fish_mat__init__10);
    std::map<std::tuple<int>, Type*> pt__fish_mat__init = {{std::make_tuple(3), &fish_mat__init__3}, {std::make_tuple(4), &fish_mat__init__4}, {std::make_tuple(5), &fish_mat__init__5}, {std::make_tuple(6), &fish_mat__init__6}, {std::make_tuple(7), &fish_mat__init__7}, {std::make_tuple(8), &fish_mat__init__8}, {std::make_tuple(9), &fish_mat__init__9}, {std::make_tuple(10), &fish_mat__init__10}};
    PARAMETER(fish_mat__M__3);
    PARAMETER(fish_mat__M__4);
    PARAMETER(fish_mat__M__5);
    PARAMETER(fish_mat__M__6);
    PARAMETER(fish_mat__M__7);
    PARAMETER(fish_mat__M__8);
    PARAMETER(fish_mat__M__9);
    PARAMETER(fish_mat__M__10);
    std::map<std::tuple<int>, Type*> pt__fish_mat__M = {{std::make_tuple(3), &fish_mat__M__3}, {std::make_tuple(4), &fish_mat__M__4}, {std::make_tuple(5), &fish_mat__M__5}, {std::make_tuple(6), &fish_mat__M__6}, {std::make_tuple(7), &fish_mat__M__7}, {std::make_tuple(8), &fish_mat__M__8}, {std::make_tuple(9), &fish_mat__M__9}, {std::make_tuple(10), &fish_mat__M__10}};
    PARAMETER(fish_mat__walpha);
    PARAMETER(fish_mat__wbeta);
    PARAMETER(adist_surveyindices_log_dist_si_cpue_weight);
    PARAMETER(report_detail);
    PARAMETER(fish__f_surv__alpha);
    PARAMETER(fish__f_surv__l50);
    PARAMETER(fish_imm__bbin);
    PARAMETER(fish_imm__mat__alpha);
    PARAMETER(fish_imm__mat__l50);
    PARAMETER(fish_mat__bbin);
    PARAMETER(fish_imm__rec__proj);
    PARAMETER(fish_imm__rec__1990);
    PARAMETER(fish_imm__rec__1991);
    PARAMETER(fish_imm__rec__1992);
    PARAMETER(fish_imm__rec__1993);
    PARAMETER(fish_imm__rec__1994);
    PARAMETER(fish_imm__rec__1995);
    PARAMETER(fish_imm__rec__1996);
    PARAMETER(fish_imm__rec__1997);
    PARAMETER(fish_imm__rec__1998);
    PARAMETER(fish_imm__rec__1999);
    PARAMETER(fish_imm__rec__2000);
    PARAMETER(fish_imm__rec__2001);
    PARAMETER(fish_imm__rec__2002);
    PARAMETER(fish_imm__rec__2003);
    PARAMETER(fish_imm__rec__2004);
    PARAMETER(fish_imm__rec__2005);
    PARAMETER(fish_imm__rec__2006);
    PARAMETER(fish_imm__rec__2007);
    PARAMETER(fish_imm__rec__2008);
    PARAMETER(fish_imm__rec__2009);
    PARAMETER(fish_imm__rec__2010);
    PARAMETER(fish_imm__rec__2011);
    PARAMETER(fish_imm__rec__2012);
    PARAMETER(fish_imm__rec__2013);
    PARAMETER(fish_imm__rec__2014);
    PARAMETER(fish_imm__rec__2015);
    PARAMETER(fish_imm__rec__2016);
    PARAMETER(fish_imm__rec__2017);
    PARAMETER(fish_imm__rec__2018);
    PARAMETER(fish_imm__rec__2019);
    PARAMETER(fish_imm__rec__2020);
    PARAMETER(fish_imm__rec__2021);
    PARAMETER(fish_imm__rec__2022);
    PARAMETER(fish_imm__rec__2023);
    std::map<std::tuple<int>, Type*> pt__fish_imm__rec = {{std::make_tuple(1990), &fish_imm__rec__1990}, {std::make_tuple(1991), &fish_imm__rec__1991}, {std::make_tuple(1992), &fish_imm__rec__1992}, {std::make_tuple(1993), &fish_imm__rec__1993}, {std::make_tuple(1994), &fish_imm__rec__1994}, {std::make_tuple(1995), &fish_imm__rec__1995}, {std::make_tuple(1996), &fish_imm__rec__1996}, {std::make_tuple(1997), &fish_imm__rec__1997}, {std::make_tuple(1998), &fish_imm__rec__1998}, {std::make_tuple(1999), &fish_imm__rec__1999}, {std::make_tuple(2000), &fish_imm__rec__2000}, {std::make_tuple(2001), &fish_imm__rec__2001}, {std::make_tuple(2002), &fish_imm__rec__2002}, {std::make_tuple(2003), &fish_imm__rec__2003}, {std::make_tuple(2004), &fish_imm__rec__2004}, {std::make_tuple(2005), &fish_imm__rec__2005}, {std::make_tuple(2006), &fish_imm__rec__2006}, {std::make_tuple(2007), &fish_imm__rec__2007}, {std::make_tuple(2008), &fish_imm__rec__2008}, {std::make_tuple(2009), &fish_imm__rec__2009}, {std::make_tuple(2010), &fish_imm__rec__2010}, {std::make_tuple(2011), &fish_imm__rec__2011}, {std::make_tuple(2012), &fish_imm__rec__2012}, {std::make_tuple(2013), &fish_imm__rec__2013}, {std::make_tuple(2014), &fish_imm__rec__2014}, {std::make_tuple(2015), &fish_imm__rec__2015}, {std::make_tuple(2016), &fish_imm__rec__2016}, {std::make_tuple(2017), &fish_imm__rec__2017}, {std::make_tuple(2018), &fish_imm__rec__2018}, {std::make_tuple(2019), &fish_imm__rec__2019}, {std::make_tuple(2020), &fish_imm__rec__2020}, {std::make_tuple(2021), &fish_imm__rec__2021}, {std::make_tuple(2022), &fish_imm__rec__2022}, {std::make_tuple(2023), &fish_imm__rec__2023}};
    PARAMETER(fish_imm__rec__scalar);
    DATA_SCALAR(adist_surveyindices_log_dist_si_cpue_weight__lower);
    DATA_SCALAR(adist_surveyindices_log_dist_si_cpue_weight__upper);
    DATA_SCALAR(cdist_sumofsquares_aldist_f_surv_weight__lower);
    DATA_SCALAR(cdist_sumofsquares_aldist_f_surv_weight__upper);
    DATA_SCALAR(cdist_sumofsquares_ldist_f_surv_weight__lower);
    DATA_SCALAR(cdist_sumofsquares_ldist_f_surv_weight__upper);
    DATA_SCALAR(cdist_sumofsquares_matp_f_surv_weight__lower);
    DATA_SCALAR(cdist_sumofsquares_matp_f_surv_weight__upper);
    DATA_SCALAR(fish__f_surv__alpha__lower);
    DATA_SCALAR(fish__f_surv__alpha__upper);
    DATA_SCALAR(fish__f_surv__l50__lower);
    DATA_SCALAR(fish__f_surv__l50__upper);
    DATA_SCALAR(fish_imm__K__lower);
    DATA_SCALAR(fish_imm__K__upper);
    DATA_SCALAR(fish_imm__Linf__lower);
    DATA_SCALAR(fish_imm__Linf__upper);
    DATA_SCALAR(fish_imm__M__1__lower);
    DATA_SCALAR(fish_imm__M__1__upper);
    DATA_SCALAR(fish_imm__M__2__lower);
    DATA_SCALAR(fish_imm__M__2__upper);
    DATA_SCALAR(fish_imm__M__3__lower);
    DATA_SCALAR(fish_imm__M__3__upper);
    DATA_SCALAR(fish_imm__M__4__lower);
    DATA_SCALAR(fish_imm__M__4__upper);
    DATA_SCALAR(fish_imm__M__5__lower);
    DATA_SCALAR(fish_imm__M__5__upper);
    DATA_SCALAR(fish_imm__bbin__lower);
    DATA_SCALAR(fish_imm__bbin__upper);
    DATA_SCALAR(fish_imm__init__1__lower);
    DATA_SCALAR(fish_imm__init__1__upper);
    DATA_SCALAR(fish_imm__init__2__lower);
    DATA_SCALAR(fish_imm__init__2__upper);
    DATA_SCALAR(fish_imm__init__3__lower);
    DATA_SCALAR(fish_imm__init__3__upper);
    DATA_SCALAR(fish_imm__init__4__lower);
    DATA_SCALAR(fish_imm__init__4__upper);
    DATA_SCALAR(fish_imm__init__5__lower);
    DATA_SCALAR(fish_imm__init__5__upper);
    DATA_SCALAR(fish_imm__init__scalar__lower);
    DATA_SCALAR(fish_imm__init__scalar__upper);
    DATA_SCALAR(fish_imm__lencv__lower);
    DATA_SCALAR(fish_imm__lencv__upper);
    DATA_SCALAR(fish_imm__mat__alpha__lower);
    DATA_SCALAR(fish_imm__mat__alpha__upper);
    DATA_SCALAR(fish_imm__mat__l50__lower);
    DATA_SCALAR(fish_imm__mat__l50__upper);
    DATA_SCALAR(fish_imm__rec__1990__lower);
    DATA_SCALAR(fish_imm__rec__1990__upper);
    DATA_SCALAR(fish_imm__rec__1991__lower);
    DATA_SCALAR(fish_imm__rec__1991__upper);
    DATA_SCALAR(fish_imm__rec__1992__lower);
    DATA_SCALAR(fish_imm__rec__1992__upper);
    DATA_SCALAR(fish_imm__rec__1993__lower);
    DATA_SCALAR(fish_imm__rec__1993__upper);
    DATA_SCALAR(fish_imm__rec__1994__lower);
    DATA_SCALAR(fish_imm__rec__1994__upper);
    DATA_SCALAR(fish_imm__rec__1995__lower);
    DATA_SCALAR(fish_imm__rec__1995__upper);
    DATA_SCALAR(fish_imm__rec__1996__lower);
    DATA_SCALAR(fish_imm__rec__1996__upper);
    DATA_SCALAR(fish_imm__rec__1997__lower);
    DATA_SCALAR(fish_imm__rec__1997__upper);
    DATA_SCALAR(fish_imm__rec__1998__lower);
    DATA_SCALAR(fish_imm__rec__1998__upper);
    DATA_SCALAR(fish_imm__rec__1999__lower);
    DATA_SCALAR(fish_imm__rec__1999__upper);
    DATA_SCALAR(fish_imm__rec__2000__lower);
    DATA_SCALAR(fish_imm__rec__2000__upper);
    DATA_SCALAR(fish_imm__rec__2001__lower);
    DATA_SCALAR(fish_imm__rec__2001__upper);
    DATA_SCALAR(fish_imm__rec__2002__lower);
    DATA_SCALAR(fish_imm__rec__2002__upper);
    DATA_SCALAR(fish_imm__rec__2003__lower);
    DATA_SCALAR(fish_imm__rec__2003__upper);
    DATA_SCALAR(fish_imm__rec__2004__lower);
    DATA_SCALAR(fish_imm__rec__2004__upper);
    DATA_SCALAR(fish_imm__rec__2005__lower);
    DATA_SCALAR(fish_imm__rec__2005__upper);
    DATA_SCALAR(fish_imm__rec__2006__lower);
    DATA_SCALAR(fish_imm__rec__2006__upper);
    DATA_SCALAR(fish_imm__rec__2007__lower);
    DATA_SCALAR(fish_imm__rec__2007__upper);
    DATA_SCALAR(fish_imm__rec__2008__lower);
    DATA_SCALAR(fish_imm__rec__2008__upper);
    DATA_SCALAR(fish_imm__rec__2009__lower);
    DATA_SCALAR(fish_imm__rec__2009__upper);
    DATA_SCALAR(fish_imm__rec__2010__lower);
    DATA_SCALAR(fish_imm__rec__2010__upper);
    DATA_SCALAR(fish_imm__rec__2011__lower);
    DATA_SCALAR(fish_imm__rec__2011__upper);
    DATA_SCALAR(fish_imm__rec__2012__lower);
    DATA_SCALAR(fish_imm__rec__2012__upper);
    DATA_SCALAR(fish_imm__rec__2013__lower);
    DATA_SCALAR(fish_imm__rec__2013__upper);
    DATA_SCALAR(fish_imm__rec__2014__lower);
    DATA_SCALAR(fish_imm__rec__2014__upper);
    DATA_SCALAR(fish_imm__rec__2015__lower);
    DATA_SCALAR(fish_imm__rec__2015__upper);
    DATA_SCALAR(fish_imm__rec__2016__lower);
    DATA_SCALAR(fish_imm__rec__2016__upper);
    DATA_SCALAR(fish_imm__rec__2017__lower);
    DATA_SCALAR(fish_imm__rec__2017__upper);
    DATA_SCALAR(fish_imm__rec__2018__lower);
    DATA_SCALAR(fish_imm__rec__2018__upper);
    DATA_SCALAR(fish_imm__rec__2019__lower);
    DATA_SCALAR(fish_imm__rec__2019__upper);
    DATA_SCALAR(fish_imm__rec__2020__lower);
    DATA_SCALAR(fish_imm__rec__2020__upper);
    DATA_SCALAR(fish_imm__rec__2021__lower);
    DATA_SCALAR(fish_imm__rec__2021__upper);
    DATA_SCALAR(fish_imm__rec__2022__lower);
    DATA_SCALAR(fish_imm__rec__2022__upper);
    DATA_SCALAR(fish_imm__rec__2023__lower);
    DATA_SCALAR(fish_imm__rec__2023__upper);
    DATA_SCALAR(fish_imm__rec__proj__lower);
    DATA_SCALAR(fish_imm__rec__proj__upper);
    DATA_SCALAR(fish_imm__rec__scalar__lower);
    DATA_SCALAR(fish_imm__rec__scalar__upper);
    DATA_SCALAR(fish_imm__t0__lower);
    DATA_SCALAR(fish_imm__t0__upper);
    DATA_SCALAR(fish_imm__walpha__lower);
    DATA_SCALAR(fish_imm__walpha__upper);
    DATA_SCALAR(fish_imm__wbeta__lower);
    DATA_SCALAR(fish_imm__wbeta__upper);
    DATA_SCALAR(fish_mat__K__lower);
    DATA_SCALAR(fish_mat__K__upper);
    DATA_SCALAR(fish_mat__Linf__lower);
    DATA_SCALAR(fish_mat__Linf__upper);
    DATA_SCALAR(fish_mat__M__10__lower);
    DATA_SCALAR(fish_mat__M__10__upper);
    DATA_SCALAR(fish_mat__M__3__lower);
    DATA_SCALAR(fish_mat__M__3__upper);
    DATA_SCALAR(fish_mat__M__4__lower);
    DATA_SCALAR(fish_mat__M__4__upper);
    DATA_SCALAR(fish_mat__M__5__lower);
    DATA_SCALAR(fish_mat__M__5__upper);
    DATA_SCALAR(fish_mat__M__6__lower);
    DATA_SCALAR(fish_mat__M__6__upper);
    DATA_SCALAR(fish_mat__M__7__lower);
    DATA_SCALAR(fish_mat__M__7__upper);
    DATA_SCALAR(fish_mat__M__8__lower);
    DATA_SCALAR(fish_mat__M__8__upper);
    DATA_SCALAR(fish_mat__M__9__lower);
    DATA_SCALAR(fish_mat__M__9__upper);
    DATA_SCALAR(fish_mat__bbin__lower);
    DATA_SCALAR(fish_mat__bbin__upper);
    DATA_SCALAR(fish_mat__init__10__lower);
    DATA_SCALAR(fish_mat__init__10__upper);
    DATA_SCALAR(fish_mat__init__3__lower);
    DATA_SCALAR(fish_mat__init__3__upper);
    DATA_SCALAR(fish_mat__init__4__lower);
    DATA_SCALAR(fish_mat__init__4__upper);
    DATA_SCALAR(fish_mat__init__5__lower);
    DATA_SCALAR(fish_mat__init__5__upper);
    DATA_SCALAR(fish_mat__init__6__lower);
    DATA_SCALAR(fish_mat__init__6__upper);
    DATA_SCALAR(fish_mat__init__7__lower);
    DATA_SCALAR(fish_mat__init__7__upper);
    DATA_SCALAR(fish_mat__init__8__lower);
    DATA_SCALAR(fish_mat__init__8__upper);
    DATA_SCALAR(fish_mat__init__9__lower);
    DATA_SCALAR(fish_mat__init__9__upper);
    DATA_SCALAR(fish_mat__init__scalar__lower);
    DATA_SCALAR(fish_mat__init__scalar__upper);
    DATA_SCALAR(fish_mat__lencv__lower);
    DATA_SCALAR(fish_mat__lencv__upper);
    DATA_SCALAR(fish_mat__t0__lower);
    DATA_SCALAR(fish_mat__t0__upper);
    DATA_SCALAR(fish_mat__walpha__lower);
    DATA_SCALAR(fish_mat__walpha__upper);
    DATA_SCALAR(fish_mat__wbeta__lower);
    DATA_SCALAR(fish_mat__wbeta__upper);
    DATA_SCALAR(init__F__lower);
    DATA_SCALAR(init__F__upper);
    DATA_SCALAR(project_years__lower);
    DATA_SCALAR(project_years__upper);
    DATA_SCALAR(recage__lower);
    DATA_SCALAR(recage__upper);
    DATA_SCALAR(retro_years__lower);
    DATA_SCALAR(retro_years__upper);
    PARAMETER(cdist_sumofsquares_aldist_f_surv_weight);
    PARAMETER(cdist_sumofsquares_ldist_f_surv_weight);
    PARAMETER(cdist_sumofsquares_matp_f_surv_weight);
    auto assert_msg = [](bool expr, std::string message) -> bool {
    if (!expr) { Rf_warning(message.c_str()); return TRUE; }
    return FALSE;
};
    auto normalize_vec = [](vector<Type> a) -> vector<Type> {
    return a / avoid_zero(a.sum());
};
    auto regression_linear = [](vector<Type> N, vector<Type> I, Type fixed_intercept, Type fixed_slope) -> vector<Type> {
    // TRUE iff value is finite in both vectors
    Eigen::Matrix<bool, Eigen::Dynamic, 1> finites = N.isFinite() && I.isFinite();

    Type meanI = finites.select(I, 0).sum() / finites.count();
    Type meanN = finites.select(N, 0).sum() / finites.count();

    Type intercept, slope;
    if (std::isfinite(asDouble(fixed_slope))) {
        slope = fixed_slope;
    } else {
        slope = (finites.select(I - meanI, 0) * finites.select(N - meanN, 0)).sum()
             / avoid_zero_div(finites.select(N - meanN, 0).pow(2).sum());
    }
    if (std::isfinite(asDouble(fixed_intercept))) {
        intercept = fixed_intercept;
    } else {
        intercept = meanI - slope * meanN;
    }

    vector<Type> out(3);
    out(0) = (intercept + slope * finites.select(N, 0) - finites.select(I, intercept)).pow(2).sum();
    out(1) = intercept;
    out(2) = slope;
    return out;
};
    auto as_numeric_arr = [](array<Type> x) -> array<double> {
  array<double> out(x.size());
  for(int i=0; i<x.size(); i++)
    out(i) = asDouble(x(i));
  return out;
};
    auto nonconform_add = [](array<Type> base_ar, array<Type> extra_ar) -> array<Type> {
    assert(base_ar.size() % extra_ar.size() == 0);
    return base_ar + (extra_ar.replicate(base_ar.size() / extra_ar.size(), 1));
};
    auto nonconform_mult = [](array<Type> base_ar, array<Type> extra_ar) -> array<Type> {
    assert(base_ar.size() % extra_ar.size() == 0);
    return base_ar * (extra_ar.replicate(base_ar.size() / extra_ar.size(), 1));
};
    auto growth_bbinom = [](vector<Type> delt_l, int binn, Type beta) -> array<Type> {
        vector<Type> alpha_1 = (beta * delt_l) / (binn - delt_l);

        // possible length growth
        int na = alpha_1.size();
        int n = binn;

        vector<Type> alpha(na * (n + 1));
        // TODO: alpha.replicate(n + 1, 1) should do this, but first entry is zero?
        for (auto i = 0; i < alpha.size(); i++) alpha(i) = alpha_1(i % alpha_1.size());

        vector<Type> x((n + 1) * na);
        for (auto i = 0; i < x.size(); i++) x(i) = i / na;

        // Create a probability matrix where the columns represent the
        // probability of growing x lengthgroups for each lengthgroup
        // length group jumps are distributed according to a beta-binomial
        // distribution
        array<Type> val(na, n + 1);
        val = (lgamma((Type) n + 1) +
            lgamma((vector<Type>)(alpha + beta)) +
            lgamma((vector<Type>)(n - x + beta)) +
            lgamma((vector<Type>)(x + alpha)) -
            lgamma((vector<Type>)(n - x + 1)) -
            lgamma((vector<Type>)(x + 1)) -
            lgamma((vector<Type>)(n + alpha + beta)) -
            lgamma(beta) -
            lgamma(alpha)).exp();
        return(val);
    };
    auto g3a_grow_matrix_wgt = [](array<Type> delta_w_ar) {
    // Convert delta_l / delta_w to matrices to get 2 proper dimensions, most of this is row-based.
    matrix<Type> delta_w = delta_w_ar.matrix();
    int total_deltas = delta_w.cols();  // # Length group increases (should be +1 for the no-change group)
    int total_lgs = delta_w.rows(); // # Length groups

    matrix<Type> weight_matrix(total_lgs, total_lgs);
    weight_matrix.setZero();

    for (int lg = 0; lg < total_lgs; lg++) {
        if (lg == total_lgs - 1) {  // Can't grow beyond maximum length group
            weight_matrix.block(lg, lg, 1, total_lgs - lg) = delta_w.block(lg, 0, 1, total_lgs - lg);
        } else if(lg + total_deltas > total_lgs) {
            weight_matrix.block(lg, lg, 1, total_lgs - lg) = delta_w.block(lg, 0, 1, total_lgs - lg);
        } else {
            weight_matrix.block(lg, lg, 1, total_deltas) = delta_w.block(lg, 0, 1, total_deltas);
        }
    }
    return(weight_matrix);
};
    auto g3a_mature_continuous = [](Type plusdl, vector<Type> m0, array<Type> growth_l, Type alpha, Type beta, Type cur_step_size) -> array<Type> {
        vector<Type> ldelta(growth_l.cols());
        array<Type> out(m0.size(), growth_l.cols());

        for (int i = 0 ; i < ldelta.size(); i++) {
            ldelta[i] = plusdl * (double)i;
        }

        // NB: Need to declare/assign/return separately to get Eigen types right
        out = (m0.matrix() * (alpha * ldelta + beta * cur_step_size).matrix().transpose()).array();
        return(out);
    };
    auto g3a_grow_apply = [](matrix<Type> growth_matrix, matrix<Type> weight_matrix, vector<Type> input_num, vector<Type> input_wgt) -> array<Type> {
    int total_lgs = growth_matrix.cols(); // # Length groups

    // Apply matrices to stock
    // NB: Cast to array to get elementwise multiplication
    growth_matrix = growth_matrix.array().colwise() * input_num.array();
    weight_matrix = (weight_matrix.array().colwise() + input_wgt.array()) * growth_matrix.array();

    // Sum together all length group brackets for both length & weight
    array<Type> combined(total_lgs,2);
    combined.col(0) = growth_matrix.colwise().sum();
    combined.col(1) = weight_matrix.colwise().sum().array().rowwise() / avoid_zero_div(growth_matrix.colwise().sum()).array().transpose();
    // Length groups nothing grew into keep their previous mean weight, rather than becoming 0
    // NB: TMB evaluates both branches, so the division above still needs avoid_zero_div()
    for (int i = 0; i < total_lgs; i++) combined(i, 1) = CppAD::CondExpEq(combined(i, 0), (Type)0.0, input_wgt(i), combined(i, 1));
    return combined;
};
    auto g3a_grow_matrix_len = [](array<Type> delta_l_ar) -> matrix<Type> {
    // Convert delta_l / delta_w to matrices to get 2 proper dimensions, most of this is row-based.
    matrix<Type> delta_l = delta_l_ar.matrix();
    int total_deltas = delta_l.cols();  // # Length group increases (should be +1 for the no-change group)
    int total_lgs = delta_l.rows(); // # Length groups

    matrix<Type> growth_matrix(total_lgs, total_lgs);
    growth_matrix.setZero();

    for (int lg = 0; lg < total_lgs; lg++) {
        if (lg == total_lgs - 1) {  // Can't grow beyond maximum length group
            growth_matrix(lg, lg) = delta_l.row(lg).sum();
        } else if(lg + total_deltas > total_lgs) {
            growth_matrix.block(lg, lg, 1, total_lgs - lg) = delta_l.block(lg, 0, 1, total_lgs - lg);
            growth_matrix(lg, total_lgs - 1) = delta_l.row(lg).tail(total_deltas - (total_lgs - lg) + 1).sum();
        } else {
            growth_matrix.block(lg, lg, 1, total_deltas) = delta_l.block(lg, 0, 1, total_deltas);
        }
    }
    return(growth_matrix);
};
    int cur_time = -1;
    PARAMETER(project_years);
    int cur_year = 0;
    int start_year = 1990;
    vector<int> step_lengths(4); step_lengths.setConstant(3);
    auto step_count = (int)(step_lengths).size();
    int cur_year_projection = false;
    int end_year = 2023;
    int cur_step = 0;
    auto cur_step_size = step_lengths ( 0 ) / (double)(12);
    int cur_step_final = false;
    int fish_imm__area = 1;
    int fish_imm__minage = 1;
    int fish_imm__maxage = 5;
    DATA_VECTOR(fish_imm__midlen)
    array<Type> fish_imm__num(20,5,1); fish_imm__num.setZero();
    array<Type> fish_imm__wgt(20,5,1); fish_imm__wgt.setConstant((double)(1));
    int fish_mat__area = 1;
    int fish_mat__minage = 3;
    int fish_mat__maxage = 10;
    DATA_VECTOR(fish_mat__midlen)
    array<Type> fish_mat__num(20,8,1); fish_mat__num.setZero();
    array<Type> fish_mat__wgt(20,8,1); fish_mat__wgt.setConstant((double)(1));
    auto as_integer = [](Type v) -> int {
    return std::floor(asDouble(v));
};
    auto total_steps = (int)(step_lengths).size()*(end_year - as_integer(retro_years) - start_year + as_integer(project_years)) + (int)(step_lengths).size() - 1;
    auto total_historical_steps = as_integer(std::min((Type) total_steps,(Type) (int)(step_lengths).size()*(end_year - as_integer(retro_years) - start_year + 1) - 1));
    int adist_surveyindices_log_dist_si_cpue_model__area = 1;
    int adist_surveyindices_log_dist_si_cpue_obs__area = 1;
    array<Type> adist_surveyindices_log_dist_si_cpue_model__wgt(1,34,1); adist_surveyindices_log_dist_si_cpue_model__wgt.setConstant(NAN);
    DATA_ARRAY(adist_surveyindices_log_dist_si_cpue_obs__wgt)
    array<Type> adist_surveyindices_log_dist_si_cpue_model__regression(3,1); adist_surveyindices_log_dist_si_cpue_model__regression.setZero();
    vector<Type> adist_surveyindices_log_dist_si_cpue_model__params(2); adist_surveyindices_log_dist_si_cpue_model__params.setZero();
    Type nll = (double)(0);
    array<Type> nll_adist_surveyindices_log_dist_si_cpue__wgt(as_integer(total_steps + 1)); nll_adist_surveyindices_log_dist_si_cpue__wgt.setZero();
    array<Type> nll_adist_surveyindices_log_dist_si_cpue__weight(as_integer(total_steps + 1)); nll_adist_surveyindices_log_dist_si_cpue__weight.setZero();
    array<double> dstart_fish_imm__num(20,5,1,as_integer(total_steps + (double)(1))); dstart_fish_imm__num.setZero();
    array<double> dstart_fish_imm__wgt(20,5,1,as_integer(total_steps + (double)(1))); dstart_fish_imm__wgt.setConstant((double)(1));
    array<double> dstart_fish_mat__num(20,8,1,as_integer(total_steps + (double)(1))); dstart_fish_mat__num.setZero();
    array<double> dstart_fish_mat__wgt(20,8,1,as_integer(total_steps + (double)(1))); dstart_fish_mat__wgt.setConstant((double)(1));
    array<Type> suit_fish_imm_f_surv__report(20);
    array<Type> suit_fish_mat_f_surv__report(20);
    array<Type> cdist_sumofsquares_aldist_f_surv_model__num(23,10,34); cdist_sumofsquares_aldist_f_surv_model__num.setConstant(NAN);
    DATA_ARRAY(cdist_sumofsquares_aldist_f_surv_obs__num)
    array<Type> cdist_sumofsquares_ldist_f_surv_model__num(23,34); cdist_sumofsquares_ldist_f_surv_model__num.setConstant(NAN);
    DATA_ARRAY(cdist_sumofsquares_ldist_f_surv_obs__num)
    array<Type> cdist_sumofsquares_matp_f_surv_model__num(23,2,34); cdist_sumofsquares_matp_f_surv_model__num.setConstant(NAN);
    DATA_ARRAY(cdist_sumofsquares_matp_f_surv_obs__num)
    array<double> detail_fish_imm__predby_f_surv(20,5,1,as_integer(total_steps + (double)(1)));
    array<double> detail_fish_imm__renewalnum(20,5,1,as_integer(total_steps + (double)(1))); detail_fish_imm__renewalnum.setZero();
    array<double> detail_fish_imm_f_surv__cons(20,5,1,as_integer(total_steps + (double)(1)));
    array<double> detail_fish_imm_f_surv__suit(20,5,1,as_integer(total_steps + (double)(1)));
    array<double> detail_fish_mat__predby_f_surv(20,8,1,as_integer(total_steps + (double)(1)));
    array<double> detail_fish_mat_f_surv__cons(20,8,1,as_integer(total_steps + (double)(1)));
    array<double> detail_fish_mat_f_surv__suit(20,8,1,as_integer(total_steps + (double)(1)));
    array<Type> nll_cdist_sumofsquares_aldist_f_surv__num(as_integer(total_steps + 1)); nll_cdist_sumofsquares_aldist_f_surv__num.setZero();
    array<Type> nll_cdist_sumofsquares_aldist_f_surv__weight(as_integer(total_steps + 1)); nll_cdist_sumofsquares_aldist_f_surv__weight.setZero();
    array<Type> nll_cdist_sumofsquares_ldist_f_surv__num(as_integer(total_steps + 1)); nll_cdist_sumofsquares_ldist_f_surv__num.setZero();
    array<Type> nll_cdist_sumofsquares_ldist_f_surv__weight(as_integer(total_steps + 1)); nll_cdist_sumofsquares_ldist_f_surv__weight.setZero();
    array<Type> nll_cdist_sumofsquares_matp_f_surv__num(as_integer(total_steps + 1)); nll_cdist_sumofsquares_matp_f_surv__num.setZero();
    array<Type> nll_cdist_sumofsquares_matp_f_surv__weight(as_integer(total_steps + 1)); nll_cdist_sumofsquares_matp_f_surv__weight.setZero();
    array<Type> nll_understocking__wgt(as_integer(total_steps + 1)); nll_understocking__wgt.setZero();
    array<Type> fish_imm__totalpredate(20,5,1);
    array<Type> fish_mat__totalpredate(20,8,1);
    array<Type> f_surv__totalsuit(1);
    array<Type> fish_imm_f_surv__suit(20,5,1);
    int f_surv__area = 1;
    array<Type> fish_mat_f_surv__suit(20,8,1);
    array<Type> fish_imm_f_surv__cons(20,5,1);
    DATA_IVECTOR(landings_f_surv_keys)
    DATA_VECTOR(landings_f_surv_values)
    auto landings_f_surv = intlookup_zip(landings_f_surv_keys, landings_f_surv_values);
    array<Type> fish_mat_f_surv__cons(20,8,1);
    array<Type> fish_imm__consratio(20,5,1);
    Type fish_imm__overconsumption = (double)(0);
    array<Type> fish_imm__consconv(20,5,1);
    array<Type> fish_mat__consratio(20,8,1);
    Type fish_mat__overconsumption = (double)(0);
    array<Type> fish_mat__consconv(20,8,1);
    array<Type> fish_imm__predby_f_surv(20,5,1);
    array<Type> fish_mat__predby_f_surv(20,8,1);
    array<Type> fish_imm__transitioning_num(20,5,1); fish_imm__transitioning_num.setZero();
    array<Type> fish_imm__transitioning_wgt(20,5,1);
    int fish_imm__growth_lastcalc = -1;
    array<Type> fish_imm__growth_l(20,5);
    Type fish_imm__plusdl = (double)(5);
    array<Type> fish_imm__growth_w(20,5);
    Type fish_imm__prevtotal = (double)(0);
    int fish_mat__growth_lastcalc = -1;
    array<Type> fish_mat__growth_l(20,5);
    Type fish_mat__plusdl = (double)(5);
    array<Type> fish_mat__growth_w(20,5);
    Type fish_mat__prevtotal = (double)(0);
    array<Type> fish_imm__transitioning_remainder(20,5,1);
    array<Type> fish_imm__renewalnum(20,5,1); fish_imm__renewalnum.setZero();
    array<Type> fish_imm__renewalwgt(20,5,1); fish_imm__renewalwgt.setZero();
    DATA_IVECTOR(adist_surveyindices_log_dist_si_cpue_model__times_keys)
    DATA_IVECTOR(adist_surveyindices_log_dist_si_cpue_model__times_values)
    auto adist_surveyindices_log_dist_si_cpue_model__times = intlookup_zip(adist_surveyindices_log_dist_si_cpue_model__times_keys, adist_surveyindices_log_dist_si_cpue_model__times_values);
    array<Type> fish_imm_adist_surveyindices_log_dist_si_cpue_model_lgmatrix(1,20); fish_imm_adist_surveyindices_log_dist_si_cpue_model_lgmatrix.setConstant((double)(1));
    array<Type> fish_mat_adist_surveyindices_log_dist_si_cpue_model_lgmatrix(1,20); fish_mat_adist_surveyindices_log_dist_si_cpue_model_lgmatrix.setConstant((double)(1));
    DATA_IVECTOR(cdist_sumofsquares_aldist_f_surv_model__times_keys)
    DATA_IVECTOR(cdist_sumofsquares_aldist_f_surv_model__times_values)
    auto cdist_sumofsquares_aldist_f_surv_model__times = intlookup_zip(cdist_sumofsquares_aldist_f_surv_model__times_keys, cdist_sumofsquares_aldist_f_surv_model__times_values);
    int cdist_sumofsquares_aldist_f_surv_model__minage = 1;
    int cdist_sumofsquares_aldist_f_surv_model__maxage = 10;
    DATA_ARRAY(fish_imm_f_surv_cdist_sumofsquares_aldist_f_surv_model_lgmatrix)
    DATA_ARRAY(fish_mat_f_surv_cdist_sumofsquares_aldist_f_surv_model_lgmatrix)
    DATA_IVECTOR(cdist_sumofsquares_aldist_f_surv_obs__times_keys)
    DATA_IVECTOR(cdist_sumofsquares_aldist_f_surv_obs__times_values)
    auto cdist_sumofsquares_aldist_f_surv_obs__times = intlookup_zip(cdist_sumofsquares_aldist_f_surv_obs__times_keys, cdist_sumofsquares_aldist_f_surv_obs__times_values);
    int cdist_sumofsquares_aldist_f_surv_obs__minage = 1;
    int cdist_sumofsquares_aldist_f_surv_obs__maxage = 10;
    DATA_IVECTOR(cdist_sumofsquares_ldist_f_surv_model__times_keys)
    DATA_IVECTOR(cdist_sumofsquares_ldist_f_surv_model__times_values)
    auto cdist_sumofsquares_ldist_f_surv_model__times = intlookup_zip(cdist_sumofsquares_ldist_f_surv_model__times_keys, cdist_sumofsquares_ldist_f_surv_model__times_values);
    DATA_ARRAY(fish_imm_f_surv_cdist_sumofsquares_ldist_f_surv_model_lgmatrix)
    DATA_ARRAY(fish_mat_f_surv_cdist_sumofsquares_ldist_f_surv_model_lgmatrix)
    DATA_IVECTOR(cdist_sumofsquares_ldist_f_surv_obs__times_keys)
    DATA_IVECTOR(cdist_sumofsquares_ldist_f_surv_obs__times_values)
    auto cdist_sumofsquares_ldist_f_surv_obs__times = intlookup_zip(cdist_sumofsquares_ldist_f_surv_obs__times_keys, cdist_sumofsquares_ldist_f_surv_obs__times_values);
    DATA_IVECTOR(cdist_sumofsquares_matp_f_surv_model__times_keys)
    DATA_IVECTOR(cdist_sumofsquares_matp_f_surv_model__times_values)
    auto cdist_sumofsquares_matp_f_surv_model__times = intlookup_zip(cdist_sumofsquares_matp_f_surv_model__times_keys, cdist_sumofsquares_matp_f_surv_model__times_values);
    DATA_ARRAY(fish_imm_f_surv_cdist_sumofsquares_matp_f_surv_model_lgmatrix)
    DATA_ARRAY(fish_mat_f_surv_cdist_sumofsquares_matp_f_surv_model_lgmatrix)
    DATA_IVECTOR(cdist_sumofsquares_matp_f_surv_obs__times_keys)
    DATA_IVECTOR(cdist_sumofsquares_matp_f_surv_obs__times_values)
    auto cdist_sumofsquares_matp_f_surv_obs__times = intlookup_zip(cdist_sumofsquares_matp_f_surv_obs__times_keys, cdist_sumofsquares_matp_f_surv_obs__times_values);
    Type g3l_understocking_total = (double)(0);
    array<Type> nll_understocking__weight(as_integer(total_steps + 1)); nll_understocking__weight.setZero();
    array<Type> fish_imm_movement__transitioning_num(20,1,1);
    array<Type> fish_imm_movement__transitioning_wgt(20,1,1);
    int fish_imm_movement__area = 1;
    int fish_imm_movement__minage = 6;
    int fish_imm_movement__maxage = 6;

    while (true) {
        {
            // g3a_time: Start of time period;
            cur_time += 1;
            if ( cur_time == 0 && assert_msg(retro_years >= (double)(0), "retro_years must be >= 0") ) {
                return NAN;
            }
            if ( cur_time == 0 && assert_msg(project_years >= (double)(0), "project_years must be >= 0") ) {
                return NAN;
            }
            cur_year = start_year + ((int) std::floor(asDouble((cur_time) / ((double) step_count))));
            cur_year_projection = cur_year > end_year - retro_years;
            cur_step = (cur_time % step_count) + 1;
            cur_step_size = step_lengths ( cur_step - 1 ) / (double)(12);
            cur_step_final = cur_step == step_count;
        }
        {
            // g3a_initialconditions for fish_imm;
            {
                auto area = fish_imm__area;

                auto fish_imm__area_idx = 0;

                for (auto age = fish_imm__minage; age <= fish_imm__maxage; age++) if ( cur_time == 0 ) {
                    auto fish_imm__age_idx = age - fish_imm__minage + 1 - 1;

                    auto ren_dnorm = normalize_vec(dnorm(fish_imm__midlen, (fish_imm__Linf*((double)(1) - exp(-(double)(1)*fish_imm__K*((age - cur_step_size) - fish_imm__t0)))), avoid_zero(((fish_imm__Linf*((double)(1) - exp(-(double)(1)*fish_imm__K*((age - cur_step_size) - fish_imm__t0))))*fish_imm__lencv))));

                    auto factor = (fish_imm__init__scalar*map_extras::at_throw(pt__fish_imm__init, std::make_tuple(age), "fish_imm.init")*exp(-(double)(1)*(map_extras::at_throw(pt__fish_imm__M, std::make_tuple(age), "fish_imm.M") + init__F)*(age - recage)));

                    {
                        fish_imm__num.col(fish_imm__area_idx).col(fish_imm__age_idx) = ren_dnorm*(double)(10000)*factor;
                        fish_imm__wgt.col(fish_imm__area_idx).col(fish_imm__age_idx) = fish_imm__walpha*(fish_imm__midlen).unaryExpr([&](Type v) -> Type { return pow(v, (Type)fish_imm__wbeta); });
                    }
                }
            }
        }
        {
            // g3a_initialconditions for fish_mat;
            {
                auto area = fish_mat__area;

                auto fish_mat__area_idx = 0;

                for (auto age = fish_mat__minage; age <= fish_mat__maxage; age++) if ( cur_time == 0 ) {
                    auto fish_mat__age_idx = age - fish_mat__minage + 1 - 1;

                    auto ren_dnorm = normalize_vec(dnorm(fish_mat__midlen, (fish_mat__Linf*((double)(1) - exp(-(double)(1)*fish_mat__K*((age - cur_step_size) - fish_mat__t0)))), avoid_zero(((fish_mat__Linf*((double)(1) - exp(-(double)(1)*fish_mat__K*((age - cur_step_size) - fish_mat__t0))))*fish_mat__lencv))));

                    auto factor = (fish_mat__init__scalar*map_extras::at_throw(pt__fish_mat__init, std::make_tuple(age), "fish_mat.init")*exp(-(double)(1)*(map_extras::at_throw(pt__fish_mat__M, std::make_tuple(age), "fish_mat.M") + init__F)*(age - recage)));

                    {
                        fish_mat__num.col(fish_mat__area_idx).col(fish_mat__age_idx) = ren_dnorm*(double)(10000)*factor;
                        fish_mat__wgt.col(fish_mat__area_idx).col(fish_mat__age_idx) = fish_mat__walpha*(fish_mat__midlen).unaryExpr([&](Type v) -> Type { return pow(v, (Type)fish_mat__wbeta); });
                    }
                }
            }
        }
        {
            // g3l_abundancedistribution_surveyindices_log: Compare adist_surveyindices_log_dist_si_cpue_model to adist_surveyindices_log_dist_si_cpue_obs;
            if ( adist_surveyindices_log_dist_si_cpue_weight > (double)(0) && cur_time == total_historical_steps + 1 ) {
                auto area = adist_surveyindices_log_dist_si_cpue_model__area;

                auto adist_surveyindices_log_dist_si_cpue_model__area_idx = 0;

                if ( area == adist_surveyindices_log_dist_si_cpue_obs__area ) {
                    auto adist_surveyindices_log_dist_si_cpue_obs__area_idx = 0;

                    auto cur_regression = regression_linear(log(avoid_zero_log(adist_surveyindices_log_dist_si_cpue_model__wgt.col(adist_surveyindices_log_dist_si_cpue_model__area_idx))), log(adist_surveyindices_log_dist_si_cpue_obs__wgt.col(adist_surveyindices_log_dist_si_cpue_obs__area_idx)), NAN, (double)(1));

                    {
                        adist_surveyindices_log_dist_si_cpue_model__regression.col(adist_surveyindices_log_dist_si_cpue_model__area_idx) = cur_regression;
                        adist_surveyindices_log_dist_si_cpue_model__params ( 0 ) = cur_regression ( 1 );
                        adist_surveyindices_log_dist_si_cpue_model__params ( 1 ) = cur_regression ( 2 );
                        nll += adist_surveyindices_log_dist_si_cpue_weight*cur_regression ( 0 );
                        nll_adist_surveyindices_log_dist_si_cpue__wgt(total_historical_steps + 1 - 1) += cur_regression ( 0 );
                        nll_adist_surveyindices_log_dist_si_cpue__weight(total_historical_steps + 1 - 1) = adist_surveyindices_log_dist_si_cpue_weight;
                    }
                }
            }
        }
        if ( (cur_time <= total_steps && report_detail == 1) ) {
            dstart_fish_imm__num.col(cur_time + 1 - 1) = as_numeric_arr(fish_imm__num);
        }
        if ( (cur_time <= total_steps && report_detail == 1) ) {
            dstart_fish_imm__wgt.col(cur_time + 1 - 1) = as_numeric_arr(fish_imm__wgt);
        }
        if ( (cur_time <= total_steps && report_detail == 1) ) {
            dstart_fish_mat__num.col(cur_time + 1 - 1) = as_numeric_arr(fish_mat__num);
        }
        if ( (cur_time <= total_steps && report_detail == 1) ) {
            dstart_fish_mat__wgt.col(cur_time + 1 - 1) = as_numeric_arr(fish_mat__wgt);
        }
        if ( cur_time == 0 ) {
            suit_fish_imm_f_surv__report = (double)(1) / ((double)(1) + exp(-fish__f_surv__alpha*(fish_imm__midlen - fish__f_surv__l50)));
            REPORT(suit_fish_imm_f_surv__report);
        }
        if ( cur_time == 0 ) {
            suit_fish_mat_f_surv__report = (double)(1) / ((double)(1) + exp(-fish__f_surv__alpha*(fish_mat__midlen - fish__f_surv__l50)));
            REPORT(suit_fish_mat_f_surv__report);
        }
        if ( reporting_enabled > 0 && cur_time > total_steps ) {
            REPORT(adist_surveyindices_log_dist_si_cpue_model__params);
        }
        if ( reporting_enabled > 0 && cur_time > total_steps ) {
            REPORT(adist_surveyindices_log_dist_si_cpue_model__regression);
        }
        if ( reporting_enabled > 0 && cur_time > total_steps ) {
            REPORT(adist_surveyindices_log_dist_si_cpue_model__wgt);
        }
        if ( reporting_enabled > 0 && cur_time > total_steps ) {
            REPORT(adist_surveyindices_log_dist_si_cpue_obs__wgt);
        }
        if ( reporting_enabled > 0 && cur_time > total_steps ) {
            REPORT(cdist_sumofsquares_aldist_f_surv_model__num);
        }
        if ( reporting_enabled > 0 && cur_time > total_steps ) {
            REPORT(cdist_sumofsquares_aldist_f_surv_obs__num);
        }
        if ( reporting_enabled > 0 && cur_time > total_steps ) {
            REPORT(cdist_sumofsquares_ldist_f_surv_model__num);
        }
        if ( reporting_enabled > 0 && cur_time > total_steps ) {
            REPORT(cdist_sumofsquares_ldist_f_surv_obs__num);
        }
        if ( reporting_enabled > 0 && cur_time > total_steps ) {
            REPORT(cdist_sumofsquares_matp_f_surv_model__num);
        }
        if ( reporting_enabled > 0 && cur_time > total_steps ) {
            REPORT(cdist_sumofsquares_matp_f_surv_obs__num);
        }
        if ( reporting_enabled > 0 && cur_time > total_steps ) {
            REPORT(detail_fish_imm__predby_f_surv);
        }
        if ( reporting_enabled > 0 && cur_time > total_steps ) {
            REPORT(detail_fish_imm__renewalnum);
        }
        if ( reporting_enabled > 0 && cur_time > total_steps ) {
            REPORT(detail_fish_imm_f_surv__cons);
        }
        if ( reporting_enabled > 0 && cur_time > total_steps ) {
            REPORT(detail_fish_imm_f_surv__suit);
        }
        if ( reporting_enabled > 0 && cur_time > total_steps ) {
            REPORT(detail_fish_mat__predby_f_surv);
        }
        if ( reporting_enabled > 0 && cur_time > total_steps ) {
            REPORT(detail_fish_mat_f_surv__cons);
        }
        if ( reporting_enabled > 0 && cur_time > total_steps ) {
            REPORT(detail_fish_mat_f_surv__suit);
        }
        if ( reporting_enabled > 0 && cur_time > total_steps ) {
            REPORT(dstart_fish_imm__num);
        }
        if ( reporting_enabled > 0 && cur_time > total_steps ) {
            REPORT(dstart_fish_imm__wgt);
        }
        if ( reporting_enabled > 0 && cur_time > total_steps ) {
            REPORT(dstart_fish_mat__num);
        }
        if ( reporting_enabled > 0 && cur_time > total_steps ) {
            REPORT(dstart_fish_mat__wgt);
        }
        if ( reporting_enabled > 0 && cur_time > total_steps ) {
            REPORT(nll);
        }
        if ( reporting_enabled > 0 && cur_time > total_steps ) {
            REPORT(nll_adist_surveyindices_log_dist_si_cpue__weight);
        }
        if ( reporting_enabled > 0 && cur_time > total_steps ) {
            REPORT(nll_adist_surveyindices_log_dist_si_cpue__wgt);
        }
        if ( reporting_enabled > 0 && cur_time > total_steps ) {
            REPORT(nll_cdist_sumofsquares_aldist_f_surv__num);
        }
        if ( reporting_enabled > 0 && cur_time > total_steps ) {
            REPORT(nll_cdist_sumofsquares_aldist_f_surv__weight);
        }
        if ( reporting_enabled > 0 && cur_time > total_steps ) {
            REPORT(nll_cdist_sumofsquares_ldist_f_surv__num);
        }
        if ( reporting_enabled > 0 && cur_time > total_steps ) {
            REPORT(nll_cdist_sumofsquares_ldist_f_surv__weight);
        }
        if ( reporting_enabled > 0 && cur_time > total_steps ) {
            REPORT(nll_cdist_sumofsquares_matp_f_surv__num);
        }
        if ( reporting_enabled > 0 && cur_time > total_steps ) {
            REPORT(nll_cdist_sumofsquares_matp_f_surv__weight);
        }
        if ( reporting_enabled > 0 && cur_time > total_steps ) {
            REPORT(nll_understocking__wgt);
        }
        if ( reporting_enabled > 0 && cur_time > total_steps ) {
            REPORT(step_lengths);
        }
        {
            if ( cur_time > total_steps ) {
                return nll;
            }
        }
        fish_imm__totalpredate.setZero();
        fish_mat__totalpredate.setZero();
        f_surv__totalsuit.setZero();
        {
            auto suitability = ((double)(1) / ((double)(1) + exp(-fish__f_surv__alpha*(fish_imm__midlen - fish__f_surv__l50))));

            {
                // g3a_predate for f_surv predating fish_imm;
                fish_imm_f_surv__suit.setZero();
                {
                    auto area = fish_imm__area;

                    auto fish_imm__area_idx = 0;

                    for (auto age = fish_imm__minage; age <= fish_imm__maxage; age++) if ( area == f_surv__area ) {
                        auto fish_imm__age_idx = age - fish_imm__minage + 1 - 1;

                        auto catchability = (suitability*fish_imm__num.col(fish_imm__area_idx).col(fish_imm__age_idx)*fish_imm__wgt.col(fish_imm__area_idx).col(fish_imm__age_idx));

                        auto f_surv__area_idx = 0;

                        auto predator_area = area;

                        {
                            // Collect all suitable fish_imm biomass for f_surv;
                            fish_imm_f_surv__suit.col(fish_imm__area_idx).col(fish_imm__age_idx) = catchability;
                            f_surv__totalsuit(f_surv__area_idx) += (fish_imm_f_surv__suit.col(fish_imm__area_idx).col(fish_imm__age_idx)).sum();
                        }
                    }
                }
            }
        }
        {
            auto suitability = ((double)(1) / ((double)(1) + exp(-fish__f_surv__alpha*(fish_mat__midlen - fish__f_surv__l50))));

            {
                // g3a_predate for f_surv predating fish_mat;
                fish_mat_f_surv__suit.setZero();
                {
                    auto area = fish_mat__area;

                    auto fish_mat__area_idx = 0;

                    for (auto age = fish_mat__minage; age <= fish_mat__maxage; age++) if ( area == f_surv__area ) {
                        auto fish_mat__age_idx = age - fish_mat__minage + 1 - 1;

                        auto catchability = (suitability*fish_mat__num.col(fish_mat__area_idx).col(fish_mat__age_idx)*fish_mat__wgt.col(fish_mat__area_idx).col(fish_mat__age_idx));

                        auto f_surv__area_idx = 0;

                        auto predator_area = area;

                        {
                            // Collect all suitable fish_mat biomass for f_surv;
                            fish_mat_f_surv__suit.col(fish_mat__area_idx).col(fish_mat__age_idx) = catchability;
                            f_surv__totalsuit(f_surv__area_idx) += (fish_mat_f_surv__suit.col(fish_mat__area_idx).col(fish_mat__age_idx)).sum();
                        }
                    }
                }
            }
        }
        {
            // Scale f_surv catch of fish_imm by total expected catch;
            fish_imm_f_surv__cons.setZero();
            {
                auto area = fish_imm__area;

                auto fish_imm__area_idx = 0;

                for (auto age = fish_imm__minage; age <= fish_imm__maxage; age++) if ( area == f_surv__area ) {
                    auto fish_imm__age_idx = age - fish_imm__minage + 1 - 1;

                    auto f_surv__area_idx = 0;

                    auto predator_area = area;

                    auto total_predsuit = f_surv__totalsuit(f_surv__area_idx);

                    fish_imm_f_surv__cons.col(fish_imm__area_idx).col(fish_imm__age_idx) = (area != 1 ? (double)(0) : intlookup_getdefault(landings_f_surv, (cur_year*100 + cur_step), (double)(0)))*(fish_imm_f_surv__suit.col(fish_imm__area_idx).col(fish_imm__age_idx) / total_predsuit);
                }
            }
            fish_imm__totalpredate = nonconform_add(fish_imm__totalpredate, fish_imm_f_surv__cons);
        }
        {
            // Scale f_surv catch of fish_mat by total expected catch;
            fish_mat_f_surv__cons.setZero();
            {
                auto area = fish_mat__area;

                auto fish_mat__area_idx = 0;

                for (auto age = fish_mat__minage; age <= fish_mat__maxage; age++) if ( area == f_surv__area ) {
                    auto fish_mat__age_idx = age - fish_mat__minage + 1 - 1;

                    auto f_surv__area_idx = 0;

                    auto predator_area = area;

                    auto total_predsuit = f_surv__totalsuit(f_surv__area_idx);

                    fish_mat_f_surv__cons.col(fish_mat__area_idx).col(fish_mat__age_idx) = (area != 1 ? (double)(0) : intlookup_getdefault(landings_f_surv, (cur_year*100 + cur_step), (double)(0)))*(fish_mat_f_surv__suit.col(fish_mat__area_idx).col(fish_mat__age_idx) / total_predsuit);
                }
            }
            fish_mat__totalpredate = nonconform_add(fish_mat__totalpredate, fish_mat_f_surv__cons);
        }
        {
            // Calculate fish_imm overconsumption coefficient;
            // Apply overconsumption to fish_imm;
            fish_imm__consratio = fish_imm__totalpredate / avoid_zero_div(fish_imm__num*fish_imm__wgt);
            fish_imm__consratio = dif_pmin(fish_imm__consratio, (double)(0.95), (double)(1000));
            fish_imm__overconsumption = (fish_imm__totalpredate).sum();
            fish_imm__consconv = fish_imm__totalpredate;
            fish_imm__totalpredate = (fish_imm__num*fish_imm__wgt)*fish_imm__consratio;
            fish_imm__overconsumption -= (fish_imm__totalpredate).sum();
            fish_imm__consconv = fish_imm__totalpredate / avoid_zero_div(fish_imm__consconv);
            fish_imm__num *= ((double)(1) - fish_imm__consratio);
        }
        {
            // Calculate fish_mat overconsumption coefficient;
            // Apply overconsumption to fish_mat;
            fish_mat__consratio = fish_mat__totalpredate / avoid_zero_div(fish_mat__num*fish_mat__wgt);
            fish_mat__consratio = dif_pmin(fish_mat__consratio, (double)(0.95), (double)(1000));
            fish_mat__overconsumption = (fish_mat__totalpredate).sum();
            fish_mat__consconv = fish_mat__totalpredate;
            fish_mat__totalpredate = (fish_mat__num*fish_mat__wgt)*fish_mat__consratio;
            fish_mat__overconsumption -= (fish_mat__totalpredate).sum();
            fish_mat__consconv = fish_mat__totalpredate / avoid_zero_div(fish_mat__consconv);
            fish_mat__num *= ((double)(1) - fish_mat__consratio);
        }
        {
            // Apply overconsumption to fish_imm_f_surv__cons;
            fish_imm_f_surv__cons = nonconform_mult(fish_imm_f_surv__cons, fish_imm__consconv);
        }
        {
            // Apply overconsumption to fish_mat_f_surv__cons;
            fish_mat_f_surv__cons = nonconform_mult(fish_mat_f_surv__cons, fish_mat__consconv);
        }
        {
            fish_imm__predby_f_surv.setZero();
            fish_imm__predby_f_surv = nonconform_add(fish_imm__predby_f_surv, fish_imm_f_surv__cons);
        }
        {
            fish_mat__predby_f_surv.setZero();
            fish_mat__predby_f_surv = nonconform_add(fish_mat__predby_f_surv, fish_mat_f_surv__cons);
        }
        {
            // Natural mortality for fish_imm;
            {
                auto area = fish_imm__area;

                auto fish_imm__area_idx = 0;

                for (auto age = fish_imm__minage; age <= fish_imm__maxage; age++) {
                    auto fish_imm__age_idx = age - fish_imm__minage + 1 - 1;

                    fish_imm__num.col(fish_imm__area_idx).col(fish_imm__age_idx) *= exp(-(map_extras::at_throw(pt__fish_imm__M, std::make_tuple(age), "fish_imm.M"))*cur_step_size);
                }
            }
        }
        {
            // Natural mortality for fish_mat;
            {
                auto area = fish_mat__area;

                auto fish_mat__area_idx = 0;

                for (auto age = fish_mat__minage; age <= fish_mat__maxage; age++) {
                    auto fish_mat__age_idx = age - fish_mat__minage + 1 - 1;

                    fish_mat__num.col(fish_mat__area_idx).col(fish_mat__age_idx) *= exp(-(map_extras::at_throw(pt__fish_mat__M, std::make_tuple(age), "fish_mat.M"))*cur_step_size);
                }
            }
        }
        {
            // Reset transitioning arrays;
            fish_imm__transitioning_num.setZero();
            fish_imm__transitioning_wgt = fish_imm__wgt;
        }
        {
            auto growth_delta_l = (fish_imm__growth_lastcalc == std::floor(cur_step_size*12) ? fish_imm__growth_l : (fish_imm__growth_l = growth_bbinom(avoid_zero(avoid_zero((fish_imm__Linf - fish_imm__midlen)*((double)(1) - exp(-(fish_imm__K)*cur_step_size))) / fish_imm__plusdl), 4, avoid_zero(fish_imm__bbin))));

            auto growth_delta_w = (fish_imm__growth_lastcalc == std::floor(cur_step_size*12) ? fish_imm__growth_w : (fish_imm__growth_w = (g3a_grow_vec_rotate((fish_imm__midlen).unaryExpr([&](Type v) -> Type { return pow(v, (Type)fish_imm__wbeta); }), 4 + 1) - g3a_grow_vec_extrude((fish_imm__midlen).unaryExpr([&](Type v) -> Type { return pow(v, (Type)fish_imm__wbeta); }), 4 + 1))*fish_imm__walpha));

            auto growthmat_w = g3a_grow_matrix_wgt(growth_delta_w);

            auto maturity_ratio = dif_pminmax(g3a_mature_continuous(fish_imm__plusdl, ((double)(1) / ((double)(1) + exp(((double)(0) - fish_imm__mat__alpha*(fish_imm__midlen - fish_imm__mat__l50))))), growth_delta_l, fish_imm__mat__alpha, (double)(0), cur_step_size), (double)(0), (double)(1), (double)(1e+05));

            {
                // g3a_grow for fish_imm;
                {
                    auto area = fish_imm__area;

                    auto fish_imm__area_idx = 0;

                    for (auto age = fish_imm__minage; age <= fish_imm__maxage; age++) {
                        auto fish_imm__age_idx = age - fish_imm__minage + 1 - 1;

                        auto growthmatresult = g3a_grow_apply(g3a_grow_matrix_len(growth_delta_l*maturity_ratio), growthmat_w, fish_imm__num.col(fish_imm__area_idx).col(fish_imm__age_idx), fish_imm__wgt.col(fish_imm__area_idx).col(fish_imm__age_idx));

                        auto growthimmresult = g3a_grow_apply(g3a_grow_matrix_len(growth_delta_l*((double)(1) - maturity_ratio)), growthmat_w, fish_imm__num.col(fish_imm__area_idx).col(fish_imm__age_idx), fish_imm__wgt.col(fish_imm__area_idx).col(fish_imm__age_idx));

                        {
                            if ( false ) {
                                fish_imm__prevtotal = (fish_imm__num.col(fish_imm__area_idx).col(fish_imm__age_idx)).sum();
                            }
                            // Grow and separate maturing fish_imm;
                            fish_imm__transitioning_num.col(fish_imm__area_idx).col(fish_imm__age_idx) = growthmatresult.col(0);
                            fish_imm__transitioning_wgt.col(fish_imm__area_idx).col(fish_imm__age_idx) = growthmatresult.col(1);
                            // Grow non-maturing fish_imm;
                            fish_imm__num.col(fish_imm__area_idx).col(fish_imm__age_idx) = growthimmresult.col(0);
                            fish_imm__wgt.col(fish_imm__area_idx).col(fish_imm__age_idx) = growthimmresult.col(1);
                            if ( false ) {
                                assert_msg(CppAD::abs(fish_imm__prevtotal - (fish_imm__num.col(fish_imm__area_idx).col(fish_imm__age_idx)).sum() - (fish_imm__transitioning_num.col(fish_imm__area_idx).col(fish_imm__age_idx)).sum()) < (double)(1e-04), "g3a_growmature: fish_imm__num totals are not the same before and after growth (excluding maturation)");
                            }
                        }
                    }
                }
                fish_imm__growth_lastcalc = std::floor(cur_step_size*12);
            }
        }
        {
            auto growth_delta_l = (fish_mat__growth_lastcalc == std::floor(cur_step_size*12) ? fish_mat__growth_l : (fish_mat__growth_l = growth_bbinom(avoid_zero(avoid_zero((fish_mat__Linf - fish_mat__midlen)*((double)(1) - exp(-(fish_mat__K)*cur_step_size))) / fish_mat__plusdl), 4, avoid_zero(fish_mat__bbin))));

            auto growth_delta_w = (fish_mat__growth_lastcalc == std::floor(cur_step_size*12) ? fish_mat__growth_w : (fish_mat__growth_w = (g3a_grow_vec_rotate((fish_mat__midlen).unaryExpr([&](Type v) -> Type { return pow(v, (Type)fish_mat__wbeta); }), 4 + 1) - g3a_grow_vec_extrude((fish_mat__midlen).unaryExpr([&](Type v) -> Type { return pow(v, (Type)fish_mat__wbeta); }), 4 + 1))*fish_mat__walpha));

            auto growthmat_w = g3a_grow_matrix_wgt(growth_delta_w);

            auto growthmat_l = g3a_grow_matrix_len(growth_delta_l);

            {
                // g3a_grow for fish_mat;
                {
                    auto area = fish_mat__area;

                    auto fish_mat__area_idx = 0;

                    for (auto age = fish_mat__minage; age <= fish_mat__maxage; age++) {
                        auto fish_mat__age_idx = age - fish_mat__minage + 1 - 1;

                        auto growthresult = g3a_grow_apply(growthmat_l, growthmat_w, fish_mat__num.col(fish_mat__area_idx).col(fish_mat__age_idx), fish_mat__wgt.col(fish_mat__area_idx).col(fish_mat__age_idx));

                        {
                            if ( false ) {
                                fish_mat__prevtotal = (fish_mat__num.col(fish_mat__area_idx).col(fish_mat__age_idx)).sum();
                            }
                            // Update fish_mat using delta matrices;
                            fish_mat__num.col(fish_mat__area_idx).col(fish_mat__age_idx) = growthresult.col(0);
                            fish_mat__wgt.col(fish_mat__area_idx).col(fish_mat__age_idx) = growthresult.col(1);
                            if ( false ) {
                                assert_msg(CppAD::abs(fish_mat__prevtotal - (fish_mat__num.col(fish_mat__area_idx).col(fish_mat__age_idx)).sum()) < (double)(1e-04), "g3a_growmature: fish_mat__num totals are not the same before and after growth");
                            }
                        }
                    }
                }
                fish_mat__growth_lastcalc = std::floor(cur_step_size*12);
            }
        }
        {
            fish_imm__transitioning_remainder = fish_imm__transitioning_num;
            // Move fish_imm to fish_mat;
            {
                auto area = fish_mat__area;

                auto fish_mat__area_idx = 0;

                for (auto age = fish_mat__minage; age <= fish_mat__maxage; age++) if ( area == fish_imm__area ) {
                    auto fish_mat__age_idx = age - fish_mat__minage + 1 - 1;

                    {
                        auto fish_imm__area_idx = 0;

                        if ( age >= fish_imm__minage && age <= fish_imm__maxage ) {
                            auto fish_imm__age_idx = age - fish_imm__minage + 1 - 1;

                            {
                                // Add result to fish_mat;
                                fish_mat__wgt.col(fish_mat__area_idx).col(fish_mat__age_idx) = ratio_add_pop(fish_mat__wgt.col(fish_mat__area_idx).col(fish_mat__age_idx), fish_mat__num.col(fish_mat__area_idx).col(fish_mat__age_idx), fish_imm__transitioning_wgt.col(fish_imm__area_idx).col(fish_imm__age_idx), fish_imm__transitioning_num.col(fish_imm__area_idx).col(fish_imm__age_idx));
                                fish_mat__num.col(fish_mat__area_idx).col(fish_mat__age_idx) += fish_imm__transitioning_num.col(fish_imm__area_idx).col(fish_imm__age_idx);
                                fish_imm__transitioning_remainder.col(fish_imm__area_idx).col(fish_imm__age_idx) -= fish_imm__transitioning_num.col(fish_imm__area_idx).col(fish_imm__age_idx);
                            }
                        }
                    }
                }
            }
            // Move any unclaimed stock back to fish_imm;
            fish_imm__num += fish_imm__transitioning_remainder;
        }
        fish_imm__renewalnum.setZero();
        {
            auto factor = (map_extras::at_def(pt__fish_imm__rec, std::make_tuple(cur_year), (Type)(fish_imm__rec__proj))*fish_imm__rec__scalar);

            {
                // g3a_renewal for fish_imm;
                {
                    auto area = fish_imm__area;

                    auto fish_imm__area_idx = 0;

                    for (auto age = fish_imm__minage; age <= fish_imm__maxage; age++) if ( age == fish_imm__minage && cur_step == 1 ) {
                        auto fish_imm__age_idx = age - fish_imm__minage + 1 - 1;

                        auto ren_dnorm = normalize_vec(dnorm(fish_imm__midlen, (fish_imm__Linf*((double)(1) - exp(-(double)(1)*fish_imm__K*(age - fish_imm__t0)))), avoid_zero(((fish_imm__Linf*((double)(1) - exp(-(double)(1)*fish_imm__K*(age - fish_imm__t0))))*fish_imm__lencv))));

                        {
                            fish_imm__renewalnum.col(fish_imm__area_idx).col(fish_imm__age_idx) = ren_dnorm*(double)(10000)*factor;
                            fish_imm__renewalwgt.col(fish_imm__area_idx).col(fish_imm__age_idx) = fish_imm__walpha*(fish_imm__midlen).unaryExpr([&](Type v) -> Type { return pow(v, (Type)fish_imm__wbeta); });
                            // Add result to fish_imm;
                            fish_imm__wgt.col(fish_imm__area_idx).col(fish_imm__age_idx) = ratio_add_pop(fish_imm__wgt.col(fish_imm__area_idx).col(fish_imm__age_idx), fish_imm__num.col(fish_imm__area_idx).col(fish_imm__age_idx), fish_imm__renewalwgt.col(fish_imm__area_idx).col(fish_imm__age_idx), fish_imm__renewalnum.col(fish_imm__area_idx).col(fish_imm__age_idx));
                            fish_imm__num.col(fish_imm__area_idx).col(fish_imm__age_idx) += fish_imm__renewalnum.col(fish_imm__area_idx).col(fish_imm__age_idx);
                        }
                    }
                }
            }
        }
        {
            // g3l_bounds_penalty for adist_surveyindices_log_dist_si_cpue_weight;
            if ( cur_time == 0 && std::isfinite(asDouble(adist_surveyindices_log_dist_si_cpue_weight__lower)) && std::isfinite(asDouble(adist_surveyindices_log_dist_si_cpue_weight__upper)) ) {
                nll += (double)(1)*(pow((logspace_add((Type)((double)(1e+06)*(adist_surveyindices_log_dist_si_cpue_weight - adist_surveyindices_log_dist_si_cpue_weight__upper) / (adist_surveyindices_log_dist_si_cpue_weight__upper - adist_surveyindices_log_dist_si_cpue_weight__lower)), (Type)((double)(0))) + logspace_add((Type)((double)(1e+06)*(adist_surveyindices_log_dist_si_cpue_weight__lower - adist_surveyindices_log_dist_si_cpue_weight) / (adist_surveyindices_log_dist_si_cpue_weight__upper - adist_surveyindices_log_dist_si_cpue_weight__lower)), (Type)((double)(0)))), (Type)(double)(2)));
            }
        }
        {
            // g3l_bounds_penalty for cdist_sumofsquares_aldist_f_surv_weight;
            if ( cur_time == 0 && std::isfinite(asDouble(cdist_sumofsquares_aldist_f_surv_weight__lower)) && std::isfinite(asDouble(cdist_sumofsquares_aldist_f_surv_weight__upper)) ) {
                nll += (double)(1)*(pow((logspace_add((Type)((double)(1e+06)*(cdist_sumofsquares_aldist_f_surv_weight - cdist_sumofsquares_aldist_f_surv_weight__upper) / (cdist_sumofsquares_aldist_f_surv_weight__upper - cdist_sumofsquares_aldist_f_surv_weight__lower)), (Type)((double)(0))) + logspace_add((Type)((double)(1e+06)*(cdist_sumofsquares_aldist_f_surv_weight__lower - cdist_sumofsquares_aldist_f_surv_weight) / (cdist_sumofsquares_aldist_f_surv_weight__upper - cdist_sumofsquares_aldist_f_surv_weight__lower)), (Type)((double)(0)))), (Type)(double)(2)));
            }
        }
        {
            // g3l_bounds_penalty for cdist_sumofsquares_ldist_f_surv_weight;
            if ( cur_time == 0 && std::isfinite(asDouble(cdist_sumofsquares_ldist_f_surv_weight__lower)) && std::isfinite(asDouble(cdist_sumofsquares_ldist_f_surv_weight__upper)) ) {
                nll += (double)(1)*(pow((logspace_add((Type)((double)(1e+06)*(cdist_sumofsquares_ldist_f_surv_weight - cdist_sumofsquares_ldist_f_surv_weight__upper) / (cdist_sumofsquares_ldist_f_surv_weight__upper - cdist_sumofsquares_ldist_f_surv_weight__lower)), (Type)((double)(0))) + logspace_add((Type)((double)(1e+06)*(cdist_sumofsquares_ldist_f_surv_weight__lower - cdist_sumofsquares_ldist_f_surv_weight) / (cdist_sumofsquares_ldist_f_surv_weight__upper - cdist_sumofsquares_ldist_f_surv_weight__lower)), (Type)((double)(0)))), (Type)(double)(2)));
            }
        }
        {
            // g3l_bounds_penalty for cdist_sumofsquares_matp_f_surv_weight;
            if ( cur_time == 0 && std::isfinite(asDouble(cdist_sumofsquares_matp_f_surv_weight__lower)) && std::isfinite(asDouble(cdist_sumofsquares_matp_f_surv_weight__upper)) ) {
                nll += (double)(1)*(pow((logspace_add((Type)((double)(1e+06)*(cdist_sumofsquares_matp_f_surv_weight - cdist_sumofsquares_matp_f_surv_weight__upper) / (cdist_sumofsquares_matp_f_surv_weight__upper - cdist_sumofsquares_matp_f_surv_weight__lower)), (Type)((double)(0))) + logspace_add((Type)((double)(1e+06)*(cdist_sumofsquares_matp_f_surv_weight__lower - cdist_sumofsquares_matp_f_surv_weight) / (cdist_sumofsquares_matp_f_surv_weight__upper - cdist_sumofsquares_matp_f_surv_weight__lower)), (Type)((double)(0)))), (Type)(double)(2)));
            }
        }
        {
            // g3l_bounds_penalty for fish.f_surv.alpha;
            if ( cur_time == 0 && std::isfinite(asDouble(fish__f_surv__alpha__lower)) && std::isfinite(asDouble(fish__f_surv__alpha__upper)) ) {
                nll += (double)(1)*(pow((logspace_add((Type)((double)(1e+06)*(fish__f_surv__alpha - fish__f_surv__alpha__upper) / (fish__f_surv__alpha__upper - fish__f_surv__alpha__lower)), (Type)((double)(0))) + logspace_add((Type)((double)(1e+06)*(fish__f_surv__alpha__lower - fish__f_surv__alpha) / (fish__f_surv__alpha__upper - fish__f_surv__alpha__lower)), (Type)((double)(0)))), (Type)(double)(2)));
            }
        }
        {
            // g3l_bounds_penalty for fish.f_surv.l50;
            if ( cur_time == 0 && std::isfinite(asDouble(fish__f_surv__l50__lower)) && std::isfinite(asDouble(fish__f_surv__l50__upper)) ) {
                nll += (double)(1)*(pow((logspace_add((Type)((double)(1e+06)*(fish__f_surv__l50 - fish__f_surv__l50__upper) / (fish__f_surv__l50__upper - fish__f_surv__l50__lower)), (Type)((double)(0))) + logspace_add((Type)((double)(1e+06)*(fish__f_surv__l50__lower - fish__f_surv__l50) / (fish__f_surv__l50__upper - fish__f_surv__l50__lower)), (Type)((double)(0)))), (Type)(double)(2)));
            }
        }
        {
            // g3l_bounds_penalty for fish_imm.K;
            if ( cur_time == 0 && std::isfinite(asDouble(fish_imm__K__lower)) && std::isfinite(asDouble(fish_imm__K__upper)) ) {
                nll += (double)(1)*(pow((logspace_add((Type)((double)(1e+06)*(fish_imm__K - fish_imm__K__upper) / (fish_imm__K__upper - fish_imm__K__lower)), (Type)((double)(0))) + logspace_add((Type)((double)(1e+06)*(fish_imm__K__lower - fish_imm__K) / (fish_imm__K__upper - fish_imm__K__lower)), (Type)((double)(0)))), (Type)(double)(2)));
            }
        }
        {
            // g3l_bounds_penalty for fish_imm.Linf;
            if ( cur_time == 0 && std::isfinite(asDouble(fish_imm__Linf__lower)) && std::isfinite(asDouble(fish_imm__Linf__upper)) ) {
                nll += (double)(1)*(pow((logspace_add((Type)((double)(1e+06)*(fish_imm__Linf - fish_imm__Linf__upper) / (fish_imm__Linf__upper - fish_imm__Linf__lower)), (Type)((double)(0))) + logspace_add((Type)((double)(1e+06)*(fish_imm__Linf__lower - fish_imm__Linf) / (fish_imm__Linf__upper - fish_imm__Linf__lower)), (Type)((double)(0)))), (Type)(double)(2)));
            }
        }
        {
            // g3l_bounds_penalty for fish_imm.M.1;
            if ( cur_time == 0 && std::isfinite(asDouble(fish_imm__M__1__lower)) && std::isfinite(asDouble(fish_imm__M__1__upper)) ) {
                nll += (double)(1)*(pow((logspace_add((Type)((double)(1e+06)*(fish_imm__M__1 - fish_imm__M__1__upper) / (fish_imm__M__1__upper - fish_imm__M__1__lower)), (Type)((double)(0))) + logspace_add((Type)((double)(1e+06)*(fish_imm__M__1__lower - fish_imm__M__1) / (fish_imm__M__1__upper - fish_imm__M__1__lower)), (Type)((double)(0)))), (Type)(double)(2)));
            }
        }
        {
            // g3l_bounds_penalty for fish_imm.M.2;
            if ( cur_time == 0 && std::isfinite(asDouble(fish_imm__M__2__lower)) && std::isfinite(asDouble(fish_imm__M__2__upper)) ) {
                nll += (double)(1)*(pow((logspace_add((Type)((double)(1e+06)*(fish_imm__M__2 - fish_imm__M__2__upper) / (fish_imm__M__2__upper - fish_imm__M__2__lower)), (Type)((double)(0))) + logspace_add((Type)((double)(1e+06)*(fish_imm__M__2__lower - fish_imm__M__2) / (fish_imm__M__2__upper - fish_imm__M__2__lower)), (Type)((double)(0)))), (Type)(double)(2)));
            }
        }
        {
            // g3l_bounds_penalty for fish_imm.M.3;
            if ( cur_time == 0 && std::isfinite(asDouble(fish_imm__M__3__lower)) && std::isfinite(asDouble(fish_imm__M__3__upper)) ) {
                nll += (double)(1)*(pow((logspace_add((Type)((double)(1e+06)*(fish_imm__M__3 - fish_imm__M__3__upper) / (fish_imm__M__3__upper - fish_imm__M__3__lower)), (Type)((double)(0))) + logspace_add((Type)((double)(1e+06)*(fish_imm__M__3__lower - fish_imm__M__3) / (fish_imm__M__3__upper - fish_imm__M__3__lower)), (Type)((double)(0)))), (Type)(double)(2)));
            }
        }
        {
            // g3l_bounds_penalty for fish_imm.M.4;
            if ( cur_time == 0 && std::isfinite(asDouble(fish_imm__M__4__lower)) && std::isfinite(asDouble(fish_imm__M__4__upper)) ) {
                nll += (double)(1)*(pow((logspace_add((Type)((double)(1e+06)*(fish_imm__M__4 - fish_imm__M__4__upper) / (fish_imm__M__4__upper - fish_imm__M__4__lower)), (Type)((double)(0))) + logspace_add((Type)((double)(1e+06)*(fish_imm__M__4__lower - fish_imm__M__4) / (fish_imm__M__4__upper - fish_imm__M__4__lower)), (Type)((double)(0)))), (Type)(double)(2)));
            }
        }
        {
            // g3l_bounds_penalty for fish_imm.M.5;
            if ( cur_time == 0 && std::isfinite(asDouble(fish_imm__M__5__lower)) && std::isfinite(asDouble(fish_imm__M__5__upper)) ) {
                nll += (double)(1)*(pow((logspace_add((Type)((double)(1e+06)*(fish_imm__M__5 - fish_imm__M__5__upper) / (fish_imm__M__5__upper - fish_imm__M__5__lower)), (Type)((double)(0))) + logspace_add((Type)((double)(1e+06)*(fish_imm__M__5__lower - fish_imm__M__5) / (fish_imm__M__5__upper - fish_imm__M__5__lower)), (Type)((double)(0)))), (Type)(double)(2)));
            }
        }
        {
            // g3l_bounds_penalty for fish_imm.bbin;
            if ( cur_time == 0 && std::isfinite(asDouble(fish_imm__bbin__lower)) && std::isfinite(asDouble(fish_imm__bbin__upper)) ) {
                nll += (double)(1)*(pow((logspace_add((Type)((double)(1e+06)*(fish_imm__bbin - fish_imm__bbin__upper) / (fish_imm__bbin__upper - fish_imm__bbin__lower)), (Type)((double)(0))) + logspace_add((Type)((double)(1e+06)*(fish_imm__bbin__lower - fish_imm__bbin) / (fish_imm__bbin__upper - fish_imm__bbin__lower)), (Type)((double)(0)))), (Type)(double)(2)));
            }
        }
        {
            // g3l_bounds_penalty for fish_imm.init.1;
            if ( cur_time == 0 && std::isfinite(asDouble(fish_imm__init__1__lower)) && std::isfinite(asDouble(fish_imm__init__1__upper)) ) {
                nll += (double)(1)*(pow((logspace_add((Type)((double)(1e+06)*(fish_imm__init__1 - fish_imm__init__1__upper) / (fish_imm__init__1__upper - fish_imm__init__1__lower)), (Type)((double)(0))) + logspace_add((Type)((double)(1e+06)*(fish_imm__init__1__lower - fish_imm__init__1) / (fish_imm__init__1__upper - fish_imm__init__1__lower)), (Type)((double)(0)))), (Type)(double)(2)));
            }
        }
        {
            // g3l_bounds_penalty for fish_imm.init.2;
            if ( cur_time == 0 && std::isfinite(asDouble(fish_imm__init__2__lower)) && std::isfinite(asDouble(fish_imm__init__2__upper)) ) {
                nll += (double)(1)*(pow((logspace_add((Type)((double)(1e+06)*(fish_imm__init__2 - fish_imm__init__2__upper) / (fish_imm__init__2__upper - fish_imm__init__2__lower)), (Type)((double)(0))) + logspace_add((Type)((double)(1e+06)*(fish_imm__init__2__lower - fish_imm__init__2) / (fish_imm__init__2__upper - fish_imm__init__2__lower)), (Type)((double)(0)))), (Type)(double)(2)));
            }
        }
        {
            // g3l_bounds_penalty for fish_imm.init.3;
            if ( cur_time == 0 && std::isfinite(asDouble(fish_imm__init__3__lower)) && std::isfinite(asDouble(fish_imm__init__3__upper)) ) {
                nll += (double)(1)*(pow((logspace_add((Type)((double)(1e+06)*(fish_imm__init__3 - fish_imm__init__3__upper) / (fish_imm__init__3__upper - fish_imm__init__3__lower)), (Type)((double)(0))) + logspace_add((Type)((double)(1e+06)*(fish_imm__init__3__lower - fish_imm__init__3) / (fish_imm__init__3__upper - fish_imm__init__3__lower)), (Type)((double)(0)))), (Type)(double)(2)));
            }
        }
        {
            // g3l_bounds_penalty for fish_imm.init.4;
            if ( cur_time == 0 && std::isfinite(asDouble(fish_imm__init__4__lower)) && std::isfinite(asDouble(fish_imm__init__4__upper)) ) {
                nll += (double)(1)*(pow((logspace_add((Type)((double)(1e+06)*(fish_imm__init__4 - fish_imm__init__4__upper) / (fish_imm__init__4__upper - fish_imm__init__4__lower)), (Type)((double)(0))) + logspace_add((Type)((double)(1e+06)*(fish_imm__init__4__lower - fish_imm__init__4) / (fish_imm__init__4__upper - fish_imm__init__4__lower)), (Type)((double)(0)))), (Type)(double)(2)));
            }
        }
        {
            // g3l_bounds_penalty for fish_imm.init.5;
            if ( cur_time == 0 && std::isfinite(asDouble(fish_imm__init__5__lower)) && std::isfinite(asDouble(fish_imm__init__5__upper)) ) {
                nll += (double)(1)*(pow((logspace_add((Type)((double)(1e+06)*(fish_imm__init__5 - fish_imm__init__5__upper) / (fish_imm__init__5__upper - fish_imm__init__5__lower)), (Type)((double)(0))) + logspace_add((Type)((double)(1e+06)*(fish_imm__init__5__lower - fish_imm__init__5) / (fish_imm__init__5__upper - fish_imm__init__5__lower)), (Type)((double)(0)))), (Type)(double)(2)));
            }
        }
        {
            // g3l_bounds_penalty for fish_imm.init.scalar;
            if ( cur_time == 0 && std::isfinite(asDouble(fish_imm__init__scalar__lower)) && std::isfinite(asDouble(fish_imm__init__scalar__upper)) ) {
                nll += (double)(1)*(pow((logspace_add((Type)((double)(1e+06)*(fish_imm__init__scalar - fish_imm__init__scalar__upper) / (fish_imm__init__scalar__upper - fish_imm__init__scalar__lower)), (Type)((double)(0))) + logspace_add((Type)((double)(1e+06)*(fish_imm__init__scalar__lower - fish_imm__init__scalar) / (fish_imm__init__scalar__upper - fish_imm__init__scalar__lower)), (Type)((double)(0)))), (Type)(double)(2)));
            }
        }
        {
            // g3l_bounds_penalty for fish_imm.lencv;
            if ( cur_time == 0 && std::isfinite(asDouble(fish_imm__lencv__lower)) && std::isfinite(asDouble(fish_imm__lencv__upper)) ) {
                nll += (double)(1)*(pow((logspace_add((Type)((double)(1e+06)*(fish_imm__lencv - fish_imm__lencv__upper) / (fish_imm__lencv__upper - fish_imm__lencv__lower)), (Type)((double)(0))) + logspace_add((Type)((double)(1e+06)*(fish_imm__lencv__lower - fish_imm__lencv) / (fish_imm__lencv__upper - fish_imm__lencv__lower)), (Type)((double)(0)))), (Type)(double)(2)));
            }
        }
        {
            // g3l_bounds_penalty for fish_imm.mat.alpha;
            if ( cur_time == 0 && std::isfinite(asDouble(fish_imm__mat__alpha__lower)) && std::isfinite(asDouble(fish_imm__mat__alpha__upper)) ) {
                nll += (double)(1)*(pow((logspace_add((Type)((double)(1e+06)*(fish_imm__mat__alpha - fish_imm__mat__alpha__upper) / (fish_imm__mat__alpha__upper - fish_imm__mat__alpha__lower)), (Type)((double)(0))) + logspace_add((Type)((double)(1e+06)*(fish_imm__mat__alpha__lower - fish_imm__mat__alpha) / (fish_imm__mat__alpha__upper - fish_imm__mat__alpha__lower)), (Type)((double)(0)))), (Type)(double)(2)));
            }
        }
        {
            // g3l_bounds_penalty for fish_imm.mat.l50;
            if ( cur_time == 0 && std::isfinite(asDouble(fish_imm__mat__l50__lower)) && std::isfinite(asDouble(fish_imm__mat__l50__upper)) ) {
                nll += (double)(1)*(pow((logspace_add((Type)((double)(1e+06)*(fish_imm__mat__l50 - fish_imm__mat__l50__upper) / (fish_imm__mat__l50__upper - fish_imm__mat__l50__lower)), (Type)((double)(0))) + logspace_add((Type)((double)(1e+06)*(fish_imm__mat__l50__lower - fish_imm__mat__l50) / (fish_imm__mat__l50__upper - fish_imm__mat__l50__lower)), (Type)((double)(0)))), (Type)(double)(2)));
            }
        }
        {
            // g3l_bounds_penalty for fish_imm.rec.1990;
            if ( cur_time == 0 && std::isfinite(asDouble(fish_imm__rec__1990__lower)) && std::isfinite(asDouble(fish_imm__rec__1990__upper)) ) {
                nll += (double)(1)*(pow((logspace_add((Type)((double)(1e+06)*(fish_imm__rec__1990 - fish_imm__rec__1990__upper) / (fish_imm__rec__1990__upper - fish_imm__rec__1990__lower)), (Type)((double)(0))) + logspace_add((Type)((double)(1e+06)*(fish_imm__rec__1990__lower - fish_imm__rec__1990) / (fish_imm__rec__1990__upper - fish_imm__rec__1990__lower)), (Type)((double)(0)))), (Type)(double)(2)));
            }
        }
        {
            // g3l_bounds_penalty for fish_imm.rec.1991;
            if ( cur_time == 0 && std::isfinite(asDouble(fish_imm__rec__1991__lower)) && std::isfinite(asDouble(fish_imm__rec__1991__upper)) ) {
                nll += (double)(1)*(pow((logspace_add((Type)((double)(1e+06)*(fish_imm__rec__1991 - fish_imm__rec__1991__upper) / (fish_imm__rec__1991__upper - fish_imm__rec__1991__lower)), (Type)((double)(0))) + logspace_add((Type)((double)(1e+06)*(fish_imm__rec__1991__lower - fish_imm__rec__1991) / (fish_imm__rec__1991__upper - fish_imm__rec__1991__lower)), (Type)((double)(0)))), (Type)(double)(2)));
            }
        }
        {
            // g3l_bounds_penalty for fish_imm.rec.1992;
            if ( cur_time == 0 && std::isfinite(asDouble(fish_imm__rec__1992__lower)) && std::isfinite(asDouble(fish_imm__rec__1992__upper)) ) {
                nll += (double)(1)*(pow((logspace_add((Type)((double)(1e+06)*(fish_imm__rec__1992 - fish_imm__rec__1992__upper) / (fish_imm__rec__1992__upper - fish_imm__rec__1992__lower)), (Type)((double)(0))) + logspace_add((Type)((double)(1e+06)*(fish_imm__rec__1992__lower - fish_imm__rec__1992) / (fish_imm__rec__1992__upper - fish_imm__rec__1992__lower)), (Type)((double)(0)))), (Type)(double)(2)));
            }
        }
        {
            // g3l_bounds_penalty for fish_imm.rec.1993;
            if ( cur_time == 0 && std::isfinite(asDouble(fish_imm__rec__1993__lower)) && std::isfinite(asDouble(fish_imm__rec__1993__upper)) ) {
                nll += (double)(1)*(pow((logspace_add((Type)((double)(1e+06)*(fish_imm__rec__1993 - fish_imm__rec__1993__upper) / (fish_imm__rec__1993__upper - fish_imm__rec__1993__lower)), (Type)((double)(0))) + logspace_add((Type)((double)(1e+06)*(fish_imm__rec__1993__lower - fish_imm__rec__1993) / (fish_imm__rec__1993__upper - fish_imm__rec__1993__lower)), (Type)((double)(0)))), (Type)(double)(2)));
            }
        }
        {
            // g3l_bounds_penalty for fish_imm.rec.1994;
            if ( cur_time == 0 && std::isfinite(asDouble(fish_imm__rec__1994__lower)) && std::isfinite(asDouble(fish_imm__rec__1994__upper)) ) {
                nll += (double)(1)*(pow((logspace_add((Type)((double)(1e+06)*(fish_imm__rec__1994 - fish_imm__rec__1994__upper) / (fish_imm__rec__1994__upper - fish_imm__rec__1994__lower)), (Type)((double)(0))) + logspace_add((Type)((double)(1e+06)*(fish_imm__rec__1994__lower - fish_imm__rec__1994) / (fish_imm__rec__1994__upper - fish_imm__rec__1994__lower)), (Type)((double)(0)))), (Type)(double)(2)));
            }
        }
        {
            // g3l_bounds_penalty for fish_imm.rec.1995;
            if ( cur_time == 0 && std::isfinite(asDouble(fish_imm__rec__1995__lower)) && std::isfinite(asDouble(fish_imm__rec__1995__upper)) ) {
                nll += (double)(1)*(pow((logspace_add((Type)((double)(1e+06)*(fish_imm__rec__1995 - fish_imm__rec__1995__upper) / (fish_imm__rec__1995__upper - fish_imm__rec__1995__lower)), (Type)((double)(0))) + logspace_add((Type)((double)(1e+06)*(fish_imm__rec__1995__lower - fish_imm__rec__1995) / (fish_imm__rec__1995__upper - fish_imm__rec__1995__lower)), (Type)((double)(0)))), (Type)(double)(2)));
            }
        }
        {
            // g3l_bounds_penalty for fish_imm.rec.1996;
            if ( cur_time == 0 && std::isfinite(asDouble(fish_imm__rec__1996__lower)) && std::isfinite(asDouble(fish_imm__rec__1996__upper)) ) {
                nll += (double)(1)*(pow((logspace_add((Type)((double)(1e+06)*(fish_imm__rec__1996 - fish_imm__rec__1996__upper) / (fish_imm__rec__1996__upper - fish_imm__rec__1996__lower)), (Type)((double)(0))) + logspace_add((Type)((double)(1e+06)*(fish_imm__rec__1996__lower - fish_imm__rec__1996) / (fish_imm__rec__1996__upper - fish_imm__rec__1996__lower)), (Type)((double)(0)))), (Type)(double)(2)));
            }
        }
        {
            // g3l_bounds_penalty for fish_imm.rec.1997;
            if ( cur_time == 0 && std::isfinite(asDouble(fish_imm__rec__1997__lower)) && std::isfinite(asDouble(fish_imm__rec__1997__upper)) ) {
                nll += (double)(1)*(pow((logspace_add((Type)((double)(1e+06)*(fish_imm__rec__1997 - fish_imm__rec__1997__upper) / (fish_imm__rec__1997__upper - fish_imm__rec__1997__lower)), (Type)((double)(0))) + logspace_add((Type)((double)(1e+06)*(fish_imm__rec__1997__lower - fish_imm__rec__1997) / (fish_imm__rec__1997__upper - fish_imm__rec__1997__lower)), (Type)((double)(0)))), (Type)(double)(2)));
            }
        }
        {
            // g3l_bounds_penalty for fish_imm.rec.1998;
            if ( cur_time == 0 && std::isfinite(asDouble(fish_imm__rec__1998__lower)) && std::isfinite(asDouble(fish_imm__rec__1998__upper)) ) {
                nll += (double)(1)*(pow((logspace_add((Type)((double)(1e+06)*(fish_imm__rec__1998 - fish_imm__rec__1998__upper) / (fish_imm__rec__1998__upper - fish_imm__rec__1998__lower)), (Type)((double)(0))) + logspace_add((Type)((double)(1e+06)*(fish_imm__rec__1998__lower - fish_imm__rec__1998) / (fish_imm__rec__1998__upper - fish_imm__rec__1998__lower)), (Type)((double)(0)))), (Type)(double)(2)));
            }
        }
        {
            // g3l_bounds_penalty for fish_imm.rec.1999;
            if ( cur_time == 0 && std::isfinite(asDouble(fish_imm__rec__1999__lower)) && std::isfinite(asDouble(fish_imm__rec__1999__upper)) ) {
                nll += (double)(1)*(pow((logspace_add((Type)((double)(1e+06)*(fish_imm__rec__1999 - fish_imm__rec__1999__upper) / (fish_imm__rec__1999__upper - fish_imm__rec__1999__lower)), (Type)((double)(0))) + logspace_add((Type)((double)(1e+06)*(fish_imm__rec__1999__lower - fish_imm__rec__1999) / (fish_imm__rec__1999__upper - fish_imm__rec__1999__lower)), (Type)((double)(0)))), (Type)(double)(2)));
            }
        }
        {
            // g3l_bounds_penalty for fish_imm.rec.2000;
            if ( cur_time == 0 && std::isfinite(asDouble(fish_imm__rec__2000__lower)) && std::isfinite(asDouble(fish_imm__rec__2000__upper)) ) {
                nll += (double)(1)*(pow((logspace_add((Type)((double)(1e+06)*(fish_imm__rec__2000 - fish_imm__rec__2000__upper) / (fish_imm__rec__2000__upper - fish_imm__rec__2000__lower)), (Type)((double)(0))) + logspace_add((Type)((double)(1e+06)*(fish_imm__rec__2000__lower - fish_imm__rec__2000) / (fish_imm__rec__2000__upper - fish_imm__rec__2000__lower)), (Type)((double)(0)))), (Type)(double)(2)));
            }
        }
        {
            // g3l_bounds_penalty for fish_imm.rec.2001;
            if ( cur_time == 0 && std::isfinite(asDouble(fish_imm__rec__2001__lower)) && std::isfinite(asDouble(fish_imm__rec__2001__upper)) ) {
                nll += (double)(1)*(pow((logspace_add((Type)((double)(1e+06)*(fish_imm__rec__2001 - fish_imm__rec__2001__upper) / (fish_imm__rec__2001__upper - fish_imm__rec__2001__lower)), (Type)((double)(0))) + logspace_add((Type)((double)(1e+06)*(fish_imm__rec__2001__lower - fish_imm__rec__2001) / (fish_imm__rec__2001__upper - fish_imm__rec__2001__lower)), (Type)((double)(0)))), (Type)(double)(2)));
            }
        }
        {
            // g3l_bounds_penalty for fish_imm.rec.2002;
            if ( cur_time == 0 && std::isfinite(asDouble(fish_imm__rec__2002__lower)) && std::isfinite(asDouble(fish_imm__rec__2002__upper)) ) {
                nll += (double)(1)*(pow((logspace_add((Type)((double)(1e+06)*(fish_imm__rec__2002 - fish_imm__rec__2002__upper) / (fish_imm__rec__2002__upper - fish_imm__rec__2002__lower)), (Type)((double)(0))) + logspace_add((Type)((double)(1e+06)*(fish_imm__rec__2002__lower - fish_imm__rec__2002) / (fish_imm__rec__2002__upper - fish_imm__rec__2002__lower)), (Type)((double)(0)))), (Type)(double)(2)));
            }
        }
        {
            // g3l_bounds_penalty for fish_imm.rec.2003;
            if ( cur_time == 0 && std::isfinite(asDouble(fish_imm__rec__2003__lower)) && std::isfinite(asDouble(fish_imm__rec__2003__upper)) ) {
                nll += (double)(1)*(pow((logspace_add((Type)((double)(1e+06)*(fish_imm__rec__2003 - fish_imm__rec__2003__upper) / (fish_imm__rec__2003__upper - fish_imm__rec__2003__lower)), (Type)((double)(0))) + logspace_add((Type)((double)(1e+06)*(fish_imm__rec__2003__lower - fish_imm__rec__2003) / (fish_imm__rec__2003__upper - fish_imm__rec__2003__lower)), (Type)((double)(0)))), (Type)(double)(2)));
            }
        }
        {
            // g3l_bounds_penalty for fish_imm.rec.2004;
            if ( cur_time == 0 && std::isfinite(asDouble(fish_imm__rec__2004__lower)) && std::isfinite(asDouble(fish_imm__rec__2004__upper)) ) {
                nll += (double)(1)*(pow((logspace_add((Type)((double)(1e+06)*(fish_imm__rec__2004 - fish_imm__rec__2004__upper) / (fish_imm__rec__2004__upper - fish_imm__rec__2004__lower)), (Type)((double)(0))) + logspace_add((Type)((double)(1e+06)*(fish_imm__rec__2004__lower - fish_imm__rec__2004) / (fish_imm__rec__2004__upper - fish_imm__rec__2004__lower)), (Type)((double)(0)))), (Type)(double)(2)));
            }
        }
        {
            // g3l_bounds_penalty for fish_imm.rec.2005;
            if ( cur_time == 0 && std::isfinite(asDouble(fish_imm__rec__2005__lower)) && std::isfinite(asDouble(fish_imm__rec__2005__upper)) ) {
                nll += (double)(1)*(pow((logspace_add((Type)((double)(1e+06)*(fish_imm__rec__2005 - fish_imm__rec__2005__upper) / (fish_imm__rec__2005__upper - fish_imm__rec__2005__lower)), (Type)((double)(0))) + logspace_add((Type)((double)(1e+06)*(fish_imm__rec__2005__lower - fish_imm__rec__2005) / (fish_imm__rec__2005__upper - fish_imm__rec__2005__lower)), (Type)((double)(0)))), (Type)(double)(2)));
            }
        }
        {
            // g3l_bounds_penalty for fish_imm.rec.2006;
            if ( cur_time == 0 && std::isfinite(asDouble(fish_imm__rec__2006__lower)) && std::isfinite(asDouble(fish_imm__rec__2006__upper)) ) {
                nll += (double)(1)*(pow((logspace_add((Type)((double)(1e+06)*(fish_imm__rec__2006 - fish_imm__rec__2006__upper) / (fish_imm__rec__2006__upper - fish_imm__rec__2006__lower)), (Type)((double)(0))) + logspace_add((Type)((double)(1e+06)*(fish_imm__rec__2006__lower - fish_imm__rec__2006) / (fish_imm__rec__2006__upper - fish_imm__rec__2006__lower)), (Type)((double)(0)))), (Type)(double)(2)));
            }
        }
        {
            // g3l_bounds_penalty for fish_imm.rec.2007;
            if ( cur_time == 0 && std::isfinite(asDouble(fish_imm__rec__2007__lower)) && std::isfinite(asDouble(fish_imm__rec__2007__upper)) ) {
                nll += (double)(1)*(pow((logspace_add((Type)((double)(1e+06)*(fish_imm__rec__2007 - fish_imm__rec__2007__upper) / (fish_imm__rec__2007__upper - fish_imm__rec__2007__lower)), (Type)((double)(0))) + logspace_add((Type)((double)(1e+06)*(fish_imm__rec__2007__lower - fish_imm__rec__2007) / (fish_imm__rec__2007__upper - fish_imm__rec__2007__lower)), (Type)((double)(0)))), (Type)(double)(2)));
            }
        }
        {
            // g3l_bounds_penalty for fish_imm.rec.2008;
            if ( cur_time == 0 && std::isfinite(asDouble(fish_imm__rec__2008__lower)) && std::isfinite(asDouble(fish_imm__rec__2008__upper)) ) {
                nll += (double)(1)*(pow((logspace_add((Type)((double)(1e+06)*(fish_imm__rec__2008 - fish_imm__rec__2008__upper) / (fish_imm__rec__2008__upper - fish_imm__rec__2008__lower)), (Type)((double)(0))) + logspace_add((Type)((double)(1e+06)*(fish_imm__rec__2008__lower - fish_imm__rec__2008) / (fish_imm__rec__2008__upper - fish_imm__rec__2008__lower)), (Type)((double)(0)))), (Type)(double)(2)));
            }
        }
        {
            // g3l_bounds_penalty for fish_imm.rec.2009;
            if ( cur_time == 0 && std::isfinite(asDouble(fish_imm__rec__2009__lower)) && std::isfinite(asDouble(fish_imm__rec__2009__upper)) ) {
                nll += (double)(1)*(pow((logspace_add((Type)((double)(1e+06)*(fish_imm__rec__2009 - fish_imm__rec__2009__upper) / (fish_imm__rec__2009__upper - fish_imm__rec__2009__lower)), (Type)((double)(0))) + logspace_add((Type)((double)(1e+06)*(fish_imm__rec__2009__lower - fish_imm__rec__2009) / (fish_imm__rec__2009__upper - fish_imm__rec__2009__lower)), (Type)((double)(0)))), (Type)(double)(2)));
            }
        }
        {
            // g3l_bounds_penalty for fish_imm.rec.2010;
            if ( cur_time == 0 && std::isfinite(asDouble(fish_imm__rec__2010__lower)) && std::isfinite(asDouble(fish_imm__rec__2010__upper)) ) {
                nll += (double)(1)*(pow((logspace_add((Type)((double)(1e+06)*(fish_imm__rec__2010 - fish_imm__rec__2010__upper) / (fish_imm__rec__2010__upper - fish_imm__rec__2010__lower)), (Type)((double)(0))) + logspace_add((Type)((double)(1e+06)*(fish_imm__rec__2010__lower - fish_imm__rec__2010) / (fish_imm__rec__2010__upper - fish_imm__rec__2010__lower)), (Type)((double)(0)))), (Type)(double)(2)));
            }
        }
        {
            // g3l_bounds_penalty for fish_imm.rec.2011;
            if ( cur_time == 0 && std::isfinite(asDouble(fish_imm__rec__2011__lower)) && std::isfinite(asDouble(fish_imm__rec__2011__upper)) ) {
                nll += (double)(1)*(pow((logspace_add((Type)((double)(1e+06)*(fish_imm__rec__2011 - fish_imm__rec__2011__upper) / (fish_imm__rec__2011__upper - fish_imm__rec__2011__lower)), (Type)((double)(0))) + logspace_add((Type)((double)(1e+06)*(fish_imm__rec__2011__lower - fish_imm__rec__2011) / (fish_imm__rec__2011__upper - fish_imm__rec__2011__lower)), (Type)((double)(0)))), (Type)(double)(2)));
            }
        }
        {
            // g3l_bounds_penalty for fish_imm.rec.2012;
            if ( cur_time == 0 && std::isfinite(asDouble(fish_imm__rec__2012__lower)) && std::isfinite(asDouble(fish_imm__rec__2012__upper)) ) {
                nll += (double)(1)*(pow((logspace_add((Type)((double)(1e+06)*(fish_imm__rec__2012 - fish_imm__rec__2012__upper) / (fish_imm__rec__2012__upper - fish_imm__rec__2012__lower)), (Type)((double)(0))) + logspace_add((Type)((double)(1e+06)*(fish_imm__rec__2012__lower - fish_imm__rec__2012) / (fish_imm__rec__2012__upper - fish_imm__rec__2012__lower)), (Type)((double)(0)))), (Type)(double)(2)));
            }
        }
        {
            // g3l_bounds_penalty for fish_imm.rec.2013;
            if ( cur_time == 0 && std::isfinite(asDouble(fish_imm__rec__2013__lower)) && std::isfinite(asDouble(fish_imm__rec__2013__upper)) ) {
                nll += (double)(1)*(pow((logspace_add((Type)((double)(1e+06)*(fish_imm__rec__2013 - fish_imm__rec__2013__upper) / (fish_imm__rec__2013__upper - fish_imm__rec__2013__lower)), (Type)((double)(0))) + logspace_add((Type)((double)(1e+06)*(fish_imm__rec__2013__lower - fish_imm__rec__2013) / (fish_imm__rec__2013__upper - fish_imm__rec__2013__lower)), (Type)((double)(0)))), (Type)(double)(2)));
            }
        }
        {
            // g3l_bounds_penalty for fish_imm.rec.2014;
            if ( cur_time == 0 && std::isfinite(asDouble(fish_imm__rec__2014__lower)) && std::isfinite(asDouble(fish_imm__rec__2014__upper)) ) {
                nll += (double)(1)*(pow((logspace_add((Type)((double)(1e+06)*(fish_imm__rec__2014 - fish_imm__rec__2014__upper) / (fish_imm__rec__2014__upper - fish_imm__rec__2014__lower)), (Type)((double)(0))) + logspace_add((Type)((double)(1e+06)*(fish_imm__rec__2014__lower - fish_imm__rec__2014) / (fish_imm__rec__2014__upper - fish_imm__rec__2014__lower)), (Type)((double)(0)))), (Type)(double)(2)));
            }
        }
        {
            // g3l_bounds_penalty for fish_imm.rec.2015;
            if ( cur_time == 0 && std::isfinite(asDouble(fish_imm__rec__2015__lower)) && std::isfinite(asDouble(fish_imm__rec__2015__upper)) ) {
                nll += (double)(1)*(pow((logspace_add((Type)((double)(1e+06)*(fish_imm__rec__2015 - fish_imm__rec__2015__upper) / (fish_imm__rec__2015__upper - fish_imm__rec__2015__lower)), (Type)((double)(0))) + logspace_add((Type)((double)(1e+06)*(fish_imm__rec__2015__lower - fish_imm__rec__2015) / (fish_imm__rec__2015__upper - fish_imm__rec__2015__lower)), (Type)((double)(0)))), (Type)(double)(2)));
            }
        }
        {
            // g3l_bounds_penalty for fish_imm.rec.2016;
            if ( cur_time == 0 && std::isfinite(asDouble(fish_imm__rec__2016__lower)) && std::isfinite(asDouble(fish_imm__rec__2016__upper)) ) {
                nll += (double)(1)*(pow((logspace_add((Type)((double)(1e+06)*(fish_imm__rec__2016 - fish_imm__rec__2016__upper) / (fish_imm__rec__2016__upper - fish_imm__rec__2016__lower)), (Type)((double)(0))) + logspace_add((Type)((double)(1e+06)*(fish_imm__rec__2016__lower - fish_imm__rec__2016) / (fish_imm__rec__2016__upper - fish_imm__rec__2016__lower)), (Type)((double)(0)))), (Type)(double)(2)));
            }
        }
        {
            // g3l_bounds_penalty for fish_imm.rec.2017;
            if ( cur_time == 0 && std::isfinite(asDouble(fish_imm__rec__2017__lower)) && std::isfinite(asDouble(fish_imm__rec__2017__upper)) ) {
                nll += (double)(1)*(pow((logspace_add((Type)((double)(1e+06)*(fish_imm__rec__2017 - fish_imm__rec__2017__upper) / (fish_imm__rec__2017__upper - fish_imm__rec__2017__lower)), (Type)((double)(0))) + logspace_add((Type)((double)(1e+06)*(fish_imm__rec__2017__lower - fish_imm__rec__2017) / (fish_imm__rec__2017__upper - fish_imm__rec__2017__lower)), (Type)((double)(0)))), (Type)(double)(2)));
            }
        }
        {
            // g3l_bounds_penalty for fish_imm.rec.2018;
            if ( cur_time == 0 && std::isfinite(asDouble(fish_imm__rec__2018__lower)) && std::isfinite(asDouble(fish_imm__rec__2018__upper)) ) {
                nll += (double)(1)*(pow((logspace_add((Type)((double)(1e+06)*(fish_imm__rec__2018 - fish_imm__rec__2018__upper) / (fish_imm__rec__2018__upper - fish_imm__rec__2018__lower)), (Type)((double)(0))) + logspace_add((Type)((double)(1e+06)*(fish_imm__rec__2018__lower - fish_imm__rec__2018) / (fish_imm__rec__2018__upper - fish_imm__rec__2018__lower)), (Type)((double)(0)))), (Type)(double)(2)));
            }
        }
        {
            // g3l_bounds_penalty for fish_imm.rec.2019;
            if ( cur_time == 0 && std::isfinite(asDouble(fish_imm__rec__2019__lower)) && std::isfinite(asDouble(fish_imm__rec__2019__upper)) ) {
                nll += (double)(1)*(pow((logspace_add((Type)((double)(1e+06)*(fish_imm__rec__2019 - fish_imm__rec__2019__upper) / (fish_imm__rec__2019__upper - fish_imm__rec__2019__lower)), (Type)((double)(0))) + logspace_add((Type)((double)(1e+06)*(fish_imm__rec__2019__lower - fish_imm__rec__2019) / (fish_imm__rec__2019__upper - fish_imm__rec__2019__lower)), (Type)((double)(0)))), (Type)(double)(2)));
            }
        }
        {
            // g3l_bounds_penalty for fish_imm.rec.2020;
            if ( cur_time == 0 && std::isfinite(asDouble(fish_imm__rec__2020__lower)) && std::isfinite(asDouble(fish_imm__rec__2020__upper)) ) {
                nll += (double)(1)*(pow((logspace_add((Type)((double)(1e+06)*(fish_imm__rec__2020 - fish_imm__rec__2020__upper) / (fish_imm__rec__2020__upper - fish_imm__rec__2020__lower)), (Type)((double)(0))) + logspace_add((Type)((double)(1e+06)*(fish_imm__rec__2020__lower - fish_imm__rec__2020) / (fish_imm__rec__2020__upper - fish_imm__rec__2020__lower)), (Type)((double)(0)))), (Type)(double)(2)));
            }
        }
        {
            // g3l_bounds_penalty for fish_imm.rec.2021;
            if ( cur_time == 0 && std::isfinite(asDouble(fish_imm__rec__2021__lower)) && std::isfinite(asDouble(fish_imm__rec__2021__upper)) ) {
                nll += (double)(1)*(pow((logspace_add((Type)((double)(1e+06)*(fish_imm__rec__2021 - fish_imm__rec__2021__upper) / (fish_imm__rec__2021__upper - fish_imm__rec__2021__lower)), (Type)((double)(0))) + logspace_add((Type)((double)(1e+06)*(fish_imm__rec__2021__lower - fish_imm__rec__2021) / (fish_imm__rec__2021__upper - fish_imm__rec__2021__lower)), (Type)((double)(0)))), (Type)(double)(2)));
            }
        }
        {
            // g3l_bounds_penalty for fish_imm.rec.2022;
            if ( cur_time == 0 && std::isfinite(asDouble(fish_imm__rec__2022__lower)) && std::isfinite(asDouble(fish_imm__rec__2022__upper)) ) {
                nll += (double)(1)*(pow((logspace_add((Type)((double)(1e+06)*(fish_imm__rec__2022 - fish_imm__rec__2022__upper) / (fish_imm__rec__2022__upper - fish_imm__rec__2022__lower)), (Type)((double)(0))) + logspace_add((Type)((double)(1e+06)*(fish_imm__rec__2022__lower - fish_imm__rec__2022) / (fish_imm__rec__2022__upper - fish_imm__rec__2022__lower)), (Type)((double)(0)))), (Type)(double)(2)));
            }
        }
        {
            // g3l_bounds_penalty for fish_imm.rec.2023;
            if ( cur_time == 0 && std::isfinite(asDouble(fish_imm__rec__2023__lower)) && std::isfinite(asDouble(fish_imm__rec__2023__upper)) ) {
                nll += (double)(1)*(pow((logspace_add((Type)((double)(1e+06)*(fish_imm__rec__2023 - fish_imm__rec__2023__upper) / (fish_imm__rec__2023__upper - fish_imm__rec__2023__lower)), (Type)((double)(0))) + logspace_add((Type)((double)(1e+06)*(fish_imm__rec__2023__lower - fish_imm__rec__2023) / (fish_imm__rec__2023__upper - fish_imm__rec__2023__lower)), (Type)((double)(0)))), (Type)(double)(2)));
            }
        }
        {
            // g3l_bounds_penalty for fish_imm.rec.proj;
            if ( cur_time == 0 && std::isfinite(asDouble(fish_imm__rec__proj__lower)) && std::isfinite(asDouble(fish_imm__rec__proj__upper)) ) {
                nll += (double)(1)*(pow((logspace_add((Type)((double)(1e+06)*(fish_imm__rec__proj - fish_imm__rec__proj__upper) / (fish_imm__rec__proj__upper - fish_imm__rec__proj__lower)), (Type)((double)(0))) + logspace_add((Type)((double)(1e+06)*(fish_imm__rec__proj__lower - fish_imm__rec__proj) / (fish_imm__rec__proj__upper - fish_imm__rec__proj__lower)), (Type)((double)(0)))), (Type)(double)(2)));
            }
        }
        {
            // g3l_bounds_penalty for fish_imm.rec.scalar;
            if ( cur_time == 0 && std::isfinite(asDouble(fish_imm__rec__scalar__lower)) && std::isfinite(asDouble(fish_imm__rec__scalar__upper)) ) {
                nll += (double)(1)*(pow((logspace_add((Type)((double)(1e+06)*(fish_imm__rec__scalar - fish_imm__rec__scalar__upper) / (fish_imm__rec__scalar__upper - fish_imm__rec__scalar__lower)), (Type)((double)(0))) + logspace_add((Type)((double)(1e+06)*(fish_imm__rec__scalar__lower - fish_imm__rec__scalar) / (fish_imm__rec__scalar__upper - fish_imm__rec__scalar__lower)), (Type)((double)(0)))), (Type)(double)(2)));
            }
        }
        {
            // g3l_bounds_penalty for fish_imm.t0;
            if ( cur_time == 0 && std::isfinite(asDouble(fish_imm__t0__lower)) && std::isfinite(asDouble(fish_imm__t0__upper)) ) {
                nll += (double)(1)*(pow((logspace_add((Type)((double)(1e+06)*(fish_imm__t0 - fish_imm__t0__upper) / (fish_imm__t0__upper - fish_imm__t0__lower)), (Type)((double)(0))) + logspace_add((Type)((double)(1e+06)*(fish_imm__t0__lower - fish_imm__t0) / (fish_imm__t0__upper - fish_imm__t0__lower)), (Type)((double)(0)))), (Type)(double)(2)));
            }
        }
        {
            // g3l_bounds_penalty for fish_imm.walpha;
            if ( cur_time == 0 && std::isfinite(asDouble(fish_imm__walpha__lower)) && std::isfinite(asDouble(fish_imm__walpha__upper)) ) {
                nll += (double)(1)*(pow((logspace_add((Type)((double)(1e+06)*(fish_imm__walpha - fish_imm__walpha__upper) / (fish_imm__walpha__upper - fish_imm__walpha__lower)), (Type)((double)(0))) + logspace_add((Type)((double)(1e+06)*(fish_imm__walpha__lower - fish_imm__walpha) / (fish_imm__walpha__upper - fish_imm__walpha__lower)), (Type)((double)(0)))), (Type)(double)(2)));
            }
        }
        {
            // g3l_bounds_penalty for fish_imm.wbeta;
            if ( cur_time == 0 && std::isfinite(asDouble(fish_imm__wbeta__lower)) && std::isfinite(asDouble(fish_imm__wbeta__upper)) ) {
                nll += (double)(1)*(pow((logspace_add((Type)((double)(1e+06)*(fish_imm__wbeta - fish_imm__wbeta__upper) / (fish_imm__wbeta__upper - fish_imm__wbeta__lower)), (Type)((double)(0))) + logspace_add((Type)((double)(1e+06)*(fish_imm__wbeta__lower - fish_imm__wbeta) / (fish_imm__wbeta__upper - fish_imm__wbeta__lower)), (Type)((double)(0)))), (Type)(double)(2)));
            }
        }
        {
            // g3l_bounds_penalty for fish_mat.K;
            if ( cur_time == 0 && std::isfinite(asDouble(fish_mat__K__lower)) && std::isfinite(asDouble(fish_mat__K__upper)) ) {
                nll += (double)(1)*(pow((logspace_add((Type)((double)(1e+06)*(fish_mat__K - fish_mat__K__upper) / (fish_mat__K__upper - fish_mat__K__lower)), (Type)((double)(0))) + logspace_add((Type)((double)(1e+06)*(fish_mat__K__lower - fish_mat__K) / (fish_mat__K__upper - fish_mat__K__lower)), (Type)((double)(0)))), (Type)(double)(2)));
            }
        }
        {
            // g3l_bounds_penalty for fish_mat.Linf;
            if ( cur_time == 0 && std::isfinite(asDouble(fish_mat__Linf__lower)) && std::isfinite(asDouble(fish_mat__Linf__upper)) ) {
                nll += (double)(1)*(pow((logspace_add((Type)((double)(1e+06)*(fish_mat__Linf - fish_mat__Linf__upper) / (fish_mat__Linf__upper - fish_mat__Linf__lower)), (Type)((double)(0))) + logspace_add((Type)((double)(1e+06)*(fish_mat__Linf__lower - fish_mat__Linf) / (fish_mat__Linf__upper - fish_mat__Linf__lower)), (Type)((double)(0)))), (Type)(double)(2)));
            }
        }
        {
            // g3l_bounds_penalty for fish_mat.M.10;
            if ( cur_time == 0 && std::isfinite(asDouble(fish_mat__M__10__lower)) && std::isfinite(asDouble(fish_mat__M__10__upper)) ) {
                nll += (double)(1)*(pow((logspace_add((Type)((double)(1e+06)*(fish_mat__M__10 - fish_mat__M__10__upper) / (fish_mat__M__10__upper - fish_mat__M__10__lower)), (Type)((double)(0))) + logspace_add((Type)((double)(1e+06)*(fish_mat__M__10__lower - fish_mat__M__10) / (fish_mat__M__10__upper - fish_mat__M__10__lower)), (Type)((double)(0)))), (Type)(double)(2)));
            }
        }
        {
            // g3l_bounds_penalty for fish_mat.M.3;
            if ( cur_time == 0 && std::isfinite(asDouble(fish_mat__M__3__lower)) && std::isfinite(asDouble(fish_mat__M__3__upper)) ) {
                nll += (double)(1)*(pow((logspace_add((Type)((double)(1e+06)*(fish_mat__M__3 - fish_mat__M__3__upper) / (fish_mat__M__3__upper - fish_mat__M__3__lower)), (Type)((double)(0))) + logspace_add((Type)((double)(1e+06)*(fish_mat__M__3__lower - fish_mat__M__3) / (fish_mat__M__3__upper - fish_mat__M__3__lower)), (Type)((double)(0)))), (Type)(double)(2)));
            }
        }
        {
            // g3l_bounds_penalty for fish_mat.M.4;
            if ( cur_time == 0 && std::isfinite(asDouble(fish_mat__M__4__lower)) && std::isfinite(asDouble(fish_mat__M__4__upper)) ) {
                nll += (double)(1)*(pow((logspace_add((Type)((double)(1e+06)*(fish_mat__M__4 - fish_mat__M__4__upper) / (fish_mat__M__4__upper - fish_mat__M__4__lower)), (Type)((double)(0))) + logspace_add((Type)((double)(1e+06)*(fish_mat__M__4__lower - fish_mat__M__4) / (fish_mat__M__4__upper - fish_mat__M__4__lower)), (Type)((double)(0)))), (Type)(double)(2)));
            }
        }
        {
            // g3l_bounds_penalty for fish_mat.M.5;
            if ( cur_time == 0 && std::isfinite(asDouble(fish_mat__M__5__lower)) && std::isfinite(asDouble(fish_mat__M__5__upper)) ) {
                nll += (double)(1)*(pow((logspace_add((Type)((double)(1e+06)*(fish_mat__M__5 - fish_mat__M__5__upper) / (fish_mat__M__5__upper - fish_mat__M__5__lower)), (Type)((double)(0))) + logspace_add((Type)((double)(1e+06)*(fish_mat__M__5__lower - fish_mat__M__5) / (fish_mat__M__5__upper - fish_mat__M__5__lower)), (Type)((double)(0)))), (Type)(double)(2)));
            }
        }
        {
            // g3l_bounds_penalty for fish_mat.M.6;
            if ( cur_time == 0 && std::isfinite(asDouble(fish_mat__M__6__lower)) && std::isfinite(asDouble(fish_mat__M__6__upper)) ) {
                nll += (double)(1)*(pow((logspace_add((Type)((double)(1e+06)*(fish_mat__M__6 - fish_mat__M__6__upper) / (fish_mat__M__6__upper - fish_mat__M__6__lower)), (Type)((double)(0))) + logspace_add((Type)((double)(1e+06)*(fish_mat__M__6__lower - fish_mat__M__6) / (fish_mat__M__6__upper - fish_mat__M__6__lower)), (Type)((double)(0)))), (Type)(double)(2)));
            }
        }
        {
            // g3l_bounds_penalty for fish_mat.M.7;
            if ( cur_time == 0 && std::isfinite(asDouble(fish_mat__M__7__lower)) && std::isfinite(asDouble(fish_mat__M__7__upper)) ) {
                nll += (double)(1)*(pow((logspace_add((Type)((double)(1e+06)*(fish_mat__M__7 - fish_mat__M__7__upper) / (fish_mat__M__7__upper - fish_mat__M__7__lower)), (Type)((double)(0))) + logspace_add((Type)((double)(1e+06)*(fish_mat__M__7__lower - fish_mat__M__7) / (fish_mat__M__7__upper - fish_mat__M__7__lower)), (Type)((double)(0)))), (Type)(double)(2)));
            }
        }
        {
            // g3l_bounds_penalty for fish_mat.M.8;
            if ( cur_time == 0 && std::isfinite(asDouble(fish_mat__M__8__lower)) && std::isfinite(asDouble(fish_mat__M__8__upper)) ) {
                nll += (double)(1)*(pow((logspace_add((Type)((double)(1e+06)*(fish_mat__M__8 - fish_mat__M__8__upper) / (fish_mat__M__8__upper - fish_mat__M__8__lower)), (Type)((double)(0))) + logspace_add((Type)((double)(1e+06)*(fish_mat__M__8__lower - fish_mat__M__8) / (fish_mat__M__8__upper - fish_mat__M__8__lower)), (Type)((double)(0)))), (Type)(double)(2)));
            }
        }
        {
            // g3l_bounds_penalty for fish_mat.M.9;
            if ( cur_time == 0 && std::isfinite(asDouble(fish_mat__M__9__lower)) && std::isfinite(asDouble(fish_mat__M__9__upper)) ) {
                nll += (double)(1)*(pow((logspace_add((Type)((double)(1e+06)*(fish_mat__M__9 - fish_mat__M__9__upper) / (fish_mat__M__9__upper - fish_mat__M__9__lower)), (Type)((double)(0))) + logspace_add((Type)((double)(1e+06)*(fish_mat__M__9__lower - fish_mat__M__9) / (fish_mat__M__9__upper - fish_mat__M__9__lower)), (Type)((double)(0)))), (Type)(double)(2)));
            }
        }
        {
            // g3l_bounds_penalty for fish_mat.bbin;
            if ( cur_time == 0 && std::isfinite(asDouble(fish_mat__bbin__lower)) && std::isfinite(asDouble(fish_mat__bbin__upper)) ) {
                nll += (double)(1)*(pow((logspace_add((Type)((double)(1e+06)*(fish_mat__bbin - fish_mat__bbin__upper) / (fish_mat__bbin__upper - fish_mat__bbin__lower)), (Type)((double)(0))) + logspace_add((Type)((double)(1e+06)*(fish_mat__bbin__lower - fish_mat__bbin) / (fish_mat__bbin__upper - fish_mat__bbin__lower)), (Type)((double)(0)))), (Type)(double)(2)));
            }
        }
        {
            // g3l_bounds_penalty for fish_mat.init.10;
            if ( cur_time == 0 && std::isfinite(asDouble(fish_mat__init__10__lower)) && std::isfinite(asDouble(fish_mat__init__10__upper)) ) {
                nll += (double)(1)*(pow((logspace_add((Type)((double)(1e+06)*(fish_mat__init__10 - fish_mat__init__10__upper) / (fish_mat__init__10__upper - fish_mat__init__10__lower)), (Type)((double)(0))) + logspace_add((Type)((double)(1e+06)*(fish_mat__init__10__lower - fish_mat__init__10) / (fish_mat__init__10__upper - fish_mat__init__10__lower)), (Type)((double)(0)))), (Type)(double)(2)));
            }
        }
        {
            // g3l_bounds_penalty for fish_mat.init.3;
            if ( cur_time == 0 && std::isfinite(asDouble(fish_mat__init__3__lower)) && std::isfinite(asDouble(fish_mat__init__3__upper)) ) {
                nll += (double)(1)*(pow((logspace_add((Type)((double)(1e+06)*(fish_mat__init__3 - fish_mat__init__3__upper) / (fish_mat__init__3__upper - fish_mat__init__3__lower)), (Type)((double)(0))) + logspace_add((Type)((double)(1e+06)*(fish_mat__init__3__lower - fish_mat__init__3) / (fish_mat__init__3__upper - fish_mat__init__3__lower)), (Type)((double)(0)))), (Type)(double)(2)));
            }
        }
        {
            // g3l_bounds_penalty for fish_mat.init.4;
            if ( cur_time == 0 && std::isfinite(asDouble(fish_mat__init__4__lower)) && std::isfinite(asDouble(fish_mat__init__4__upper)) ) {
                nll += (double)(1)*(pow((logspace_add((Type)((double)(1e+06)*(fish_mat__init__4 - fish_mat__init__4__upper) / (fish_mat__init__4__upper - fish_mat__init__4__lower)), (Type)((double)(0))) + logspace_add((Type)((double)(1e+06)*(fish_mat__init__4__lower - fish_mat__init__4) / (fish_mat__init__4__upper - fish_mat__init__4__lower)), (Type)((double)(0)))), (Type)(double)(2)));
            }
        }
        {
            // g3l_bounds_penalty for fish_mat.init.5;
            if ( cur_time == 0 && std::isfinite(asDouble(fish_mat__init__5__lower)) && std::isfinite(asDouble(fish_mat__init__5__upper)) ) {
                nll += (double)(1)*(pow((logspace_add((Type)((double)(1e+06)*(fish_mat__init__5 - fish_mat__init__5__upper) / (fish_mat__init__5__upper - fish_mat__init__5__lower)), (Type)((double)(0))) + logspace_add((Type)((double)(1e+06)*(fish_mat__init__5__lower - fish_mat__init__5) / (fish_mat__init__5__upper - fish_mat__init__5__lower)), (Type)((double)(0)))), (Type)(double)(2)));
            }
        }
        {
            // g3l_bounds_penalty for fish_mat.init.6;
            if ( cur_time == 0 && std::isfinite(asDouble(fish_mat__init__6__lower)) && std::isfinite(asDouble(fish_mat__init__6__upper)) ) {
                nll += (double)(1)*(pow((logspace_add((Type)((double)(1e+06)*(fish_mat__init__6 - fish_mat__init__6__upper) / (fish_mat__init__6__upper - fish_mat__init__6__lower)), (Type)((double)(0))) + logspace_add((Type)((double)(1e+06)*(fish_mat__init__6__lower - fish_mat__init__6) / (fish_mat__init__6__upper - fish_mat__init__6__lower)), (Type)((double)(0)))), (Type)(double)(2)));
            }
        }
        {
            // g3l_bounds_penalty for fish_mat.init.7;
            if ( cur_time == 0 && std::isfinite(asDouble(fish_mat__init__7__lower)) && std::isfinite(asDouble(fish_mat__init__7__upper)) ) {
                nll += (double)(1)*(pow((logspace_add((Type)((double)(1e+06)*(fish_mat__init__7 - fish_mat__init__7__upper) / (fish_mat__init__7__upper - fish_mat__init__7__lower)), (Type)((double)(0))) + logspace_add((Type)((double)(1e+06)*(fish_mat__init__7__lower - fish_mat__init__7) / (fish_mat__init__7__upper - fish_mat__init__7__lower)), (Type)((double)(0)))), (Type)(double)(2)));
            }
        }
        {
            // g3l_bounds_penalty for fish_mat.init.8;
            if ( cur_time == 0 && std::isfinite(asDouble(fish_mat__init__8__lower)) && std::isfinite(asDouble(fish_mat__init__8__upper)) ) {
                nll += (double)(1)*(pow((logspace_add((Type)((double)(1e+06)*(fish_mat__init__8 - fish_mat__init__8__upper) / (fish_mat__init__8__upper - fish_mat__init__8__lower)), (Type)((double)(0))) + logspace_add((Type)((double)(1e+06)*(fish_mat__init__8__lower - fish_mat__init__8) / (fish_mat__init__8__upper - fish_mat__init__8__lower)), (Type)((double)(0)))), (Type)(double)(2)));
            }
        }
        {
            // g3l_bounds_penalty for fish_mat.init.9;
            if ( cur_time == 0 && std::isfinite(asDouble(fish_mat__init__9__lower)) && std::isfinite(asDouble(fish_mat__init__9__upper)) ) {
                nll += (double)(1)*(pow((logspace_add((Type)((double)(1e+06)*(fish_mat__init__9 - fish_mat__init__9__upper) / (fish_mat__init__9__upper - fish_mat__init__9__lower)), (Type)((double)(0))) + logspace_add((Type)((double)(1e+06)*(fish_mat__init__9__lower - fish_mat__init__9) / (fish_mat__init__9__upper - fish_mat__init__9__lower)), (Type)((double)(0)))), (Type)(double)(2)));
            }
        }
        {
            // g3l_bounds_penalty for fish_mat.init.scalar;
            if ( cur_time == 0 && std::isfinite(asDouble(fish_mat__init__scalar__lower)) && std::isfinite(asDouble(fish_mat__init__scalar__upper)) ) {
                nll += (double)(1)*(pow((logspace_add((Type)((double)(1e+06)*(fish_mat__init__scalar - fish_mat__init__scalar__upper) / (fish_mat__init__scalar__upper - fish_mat__init__scalar__lower)), (Type)((double)(0))) + logspace_add((Type)((double)(1e+06)*(fish_mat__init__scalar__lower - fish_mat__init__scalar) / (fish_mat__init__scalar__upper - fish_mat__init__scalar__lower)), (Type)((double)(0)))), (Type)(double)(2)));
            }
        }
        {
            // g3l_bounds_penalty for fish_mat.lencv;
            if ( cur_time == 0 && std::isfinite(asDouble(fish_mat__lencv__lower)) && std::isfinite(asDouble(fish_mat__lencv__upper)) ) {
                nll += (double)(1)*(pow((logspace_add((Type)((double)(1e+06)*(fish_mat__lencv - fish_mat__lencv__upper) / (fish_mat__lencv__upper - fish_mat__lencv__lower)), (Type)((double)(0))) + logspace_add((Type)((double)(1e+06)*(fish_mat__lencv__lower - fish_mat__lencv) / (fish_mat__lencv__upper - fish_mat__lencv__lower)), (Type)((double)(0)))), (Type)(double)(2)));
            }
        }
        {
            // g3l_bounds_penalty for fish_mat.t0;
            if ( cur_time == 0 && std::isfinite(asDouble(fish_mat__t0__lower)) && std::isfinite(asDouble(fish_mat__t0__upper)) ) {
                nll += (double)(1)*(pow((logspace_add((Type)((double)(1e+06)*(fish_mat__t0 - fish_mat__t0__upper) / (fish_mat__t0__upper - fish_mat__t0__lower)), (Type)((double)(0))) + logspace_add((Type)((double)(1e+06)*(fish_mat__t0__lower - fish_mat__t0) / (fish_mat__t0__upper - fish_mat__t0__lower)), (Type)((double)(0)))), (Type)(double)(2)));
            }
        }
        {
            // g3l_bounds_penalty for fish_mat.walpha;
            if ( cur_time == 0 && std::isfinite(asDouble(fish_mat__walpha__lower)) && std::isfinite(asDouble(fish_mat__walpha__upper)) ) {
                nll += (double)(1)*(pow((logspace_add((Type)((double)(1e+06)*(fish_mat__walpha - fish_mat__walpha__upper) / (fish_mat__walpha__upper - fish_mat__walpha__lower)), (Type)((double)(0))) + logspace_add((Type)((double)(1e+06)*(fish_mat__walpha__lower - fish_mat__walpha) / (fish_mat__walpha__upper - fish_mat__walpha__lower)), (Type)((double)(0)))), (Type)(double)(2)));
            }
        }
        {
            // g3l_bounds_penalty for fish_mat.wbeta;
            if ( cur_time == 0 && std::isfinite(asDouble(fish_mat__wbeta__lower)) && std::isfinite(asDouble(fish_mat__wbeta__upper)) ) {
                nll += (double)(1)*(pow((logspace_add((Type)((double)(1e+06)*(fish_mat__wbeta - fish_mat__wbeta__upper) / (fish_mat__wbeta__upper - fish_mat__wbeta__lower)), (Type)((double)(0))) + logspace_add((Type)((double)(1e+06)*(fish_mat__wbeta__lower - fish_mat__wbeta) / (fish_mat__wbeta__upper - fish_mat__wbeta__lower)), (Type)((double)(0)))), (Type)(double)(2)));
            }
        }
        {
            // g3l_bounds_penalty for init.F;
            if ( cur_time == 0 && std::isfinite(asDouble(init__F__lower)) && std::isfinite(asDouble(init__F__upper)) ) {
                nll += (double)(1)*(pow((logspace_add((Type)((double)(1e+06)*(init__F - init__F__upper) / (init__F__upper - init__F__lower)), (Type)((double)(0))) + logspace_add((Type)((double)(1e+06)*(init__F__lower - init__F) / (init__F__upper - init__F__lower)), (Type)((double)(0)))), (Type)(double)(2)));
            }
        }
        {
            // g3l_bounds_penalty for project_years;
            if ( cur_time == 0 && std::isfinite(asDouble(project_years__lower)) && std::isfinite(asDouble(project_years__upper)) ) {
                nll += (double)(1)*(pow((logspace_add((Type)((double)(1e+06)*(project_years - project_years__upper) / (project_years__upper - project_years__lower)), (Type)((double)(0))) + logspace_add((Type)((double)(1e+06)*(project_years__lower - project_years) / (project_years__upper - project_years__lower)), (Type)((double)(0)))), (Type)(double)(2)));
            }
        }
        {
            // g3l_bounds_penalty for recage;
            if ( cur_time == 0 && std::isfinite(asDouble(recage__lower)) && std::isfinite(asDouble(recage__upper)) ) {
                nll += (double)(1)*(pow((logspace_add((Type)((double)(1e+06)*(recage - recage__upper) / (recage__upper - recage__lower)), (Type)((double)(0))) + logspace_add((Type)((double)(1e+06)*(recage__lower - recage) / (recage__upper - recage__lower)), (Type)((double)(0)))), (Type)(double)(2)));
            }
        }
        {
            // g3l_bounds_penalty for retro_years;
            if ( cur_time == 0 && std::isfinite(asDouble(retro_years__lower)) && std::isfinite(asDouble(retro_years__upper)) ) {
                nll += (double)(1)*(pow((logspace_add((Type)((double)(1e+06)*(retro_years - retro_years__upper) / (retro_years__upper - retro_years__lower)), (Type)((double)(0))) + logspace_add((Type)((double)(1e+06)*(retro_years__lower - retro_years) / (retro_years__upper - retro_years__lower)), (Type)((double)(0)))), (Type)(double)(2)));
            }
        }
        {
            // g3l_abundancedistribution_surveyindices_log: Start collecting adist_surveyindices_log_dist_si_cpue_model for this time point;
            {
                auto area = adist_surveyindices_log_dist_si_cpue_model__area;

                auto adist_surveyindices_log_dist_si_cpue_model__area_idx = 0;

                auto adist_surveyindices_log_dist_si_cpue_model__time_idx = intlookup_getdefault(adist_surveyindices_log_dist_si_cpue_model__times, (cur_year*100 + cur_step), -1) - 1;

                if ( adist_surveyindices_log_dist_si_cpue_model__time_idx >= 0 ) {
                    adist_surveyindices_log_dist_si_cpue_model__wgt.col(adist_surveyindices_log_dist_si_cpue_model__area_idx).col(adist_surveyindices_log_dist_si_cpue_model__time_idx).setZero();
                }
            }
        }
        if ( adist_surveyindices_log_dist_si_cpue_weight > (double)(0) ) {
            // g3l_abundancedistribution_surveyindices_log: Collect abundance from fish_imm for adist_surveyindices_log_dist_si_cpue;
            {
                auto area = fish_imm__area;

                auto fish_imm__area_idx = 0;

                for (auto age = fish_imm__minage; age <= fish_imm__maxage; age++) {
                    auto fish_imm__age_idx = age - fish_imm__minage + 1 - 1;

                    if ( area == adist_surveyindices_log_dist_si_cpue_model__area ) {
                        auto adist_surveyindices_log_dist_si_cpue_model__area_idx = 0;

                        auto adist_surveyindices_log_dist_si_cpue_model__time_idx = intlookup_getdefault(adist_surveyindices_log_dist_si_cpue_model__times, (cur_year*100 + cur_step), -1) - 1;

                        if ( adist_surveyindices_log_dist_si_cpue_model__time_idx >= 0 ) {
                            // Convert fish_imm to wgt;
                            adist_surveyindices_log_dist_si_cpue_model__wgt.col(adist_surveyindices_log_dist_si_cpue_model__area_idx).col(adist_surveyindices_log_dist_si_cpue_model__time_idx) += ((matrix<Type>)(fish_imm_adist_surveyindices_log_dist_si_cpue_model_lgmatrix.matrix() * ((fish_imm__num.col(fish_imm__area_idx).col(fish_imm__age_idx)*fish_imm__wgt.col(fish_imm__area_idx).col(fish_imm__age_idx))).matrix())).vec();
                        }
                    }
                }
            }
        }
        if ( adist_surveyindices_log_dist_si_cpue_weight > (double)(0) ) {
            // g3l_abundancedistribution_surveyindices_log: Collect abundance from fish_mat for adist_surveyindices_log_dist_si_cpue;
            {
                auto area = fish_mat__area;

                auto fish_mat__area_idx = 0;

                for (auto age = fish_mat__minage; age <= fish_mat__maxage; age++) {
                    auto fish_mat__age_idx = age - fish_mat__minage + 1 - 1;

                    if ( area == adist_surveyindices_log_dist_si_cpue_model__area ) {
                        auto adist_surveyindices_log_dist_si_cpue_model__area_idx = 0;

                        auto adist_surveyindices_log_dist_si_cpue_model__time_idx = intlookup_getdefault(adist_surveyindices_log_dist_si_cpue_model__times, (cur_year*100 + cur_step), -1) - 1;

                        if ( adist_surveyindices_log_dist_si_cpue_model__time_idx >= 0 ) {
                            // Convert fish_mat to wgt;
                            adist_surveyindices_log_dist_si_cpue_model__wgt.col(adist_surveyindices_log_dist_si_cpue_model__area_idx).col(adist_surveyindices_log_dist_si_cpue_model__time_idx) += ((matrix<Type>)(fish_mat_adist_surveyindices_log_dist_si_cpue_model_lgmatrix.matrix() * ((fish_mat__num.col(fish_mat__area_idx).col(fish_mat__age_idx)*fish_mat__wgt.col(fish_mat__area_idx).col(fish_mat__age_idx))).matrix())).vec();
                        }
                    }
                }
            }
        }
        {
            // g3l_catchdistribution_sumofsquares: Start collecting cdist_sumofsquares_aldist_f_surv_model for this time point;
            {
                auto cdist_sumofsquares_aldist_f_surv_model__time_idx = intlookup_getdefault(cdist_sumofsquares_aldist_f_surv_model__times, (cur_year*100 + cur_step), -1) - 1;

                if ( cdist_sumofsquares_aldist_f_surv_model__time_idx >= 0 ) {
                    for (auto age = cdist_sumofsquares_aldist_f_surv_model__minage; age <= cdist_sumofsquares_aldist_f_surv_model__maxage; age++) {
                        auto cdist_sumofsquares_aldist_f_surv_model__age_idx = age - cdist_sumofsquares_aldist_f_surv_model__minage + 1 - 1;

                        cdist_sumofsquares_aldist_f_surv_model__num.col(cdist_sumofsquares_aldist_f_surv_model__time_idx).col(cdist_sumofsquares_aldist_f_surv_model__age_idx).setZero();
                    }
                }
            }
        }
        if ( cdist_sumofsquares_aldist_f_surv_weight > (double)(0) ) {
            // g3l_catchdistribution_sumofsquares: Collect catch from f_surv/fish_imm for cdist_sumofsquares_aldist_f_surv;
            {
                auto area = fish_imm__area;

                auto fish_imm__area_idx = 0;

                for (auto age = fish_imm__minage; age <= fish_imm__maxage; age++) {
                    auto fish_imm__age_idx = age - fish_imm__minage + 1 - 1;

                    auto cdist_sumofsquares_aldist_f_surv_model__time_idx = intlookup_getdefault(cdist_sumofsquares_aldist_f_surv_model__times, (cur_year*100 + cur_step), -1) - 1;

                    if ( cdist_sumofsquares_aldist_f_surv_model__time_idx >= 0 ) {
                        if ( age >= cdist_sumofsquares_aldist_f_surv_model__minage && age <= cdist_sumofsquares_aldist_f_surv_model__maxage ) {
                            auto cdist_sumofsquares_aldist_f_surv_model__age_idx = age - cdist_sumofsquares_aldist_f_surv_model__minage + 1 - 1;

                            {
                                // Convert fish_imm_f_surv to num;
                                cdist_sumofsquares_aldist_f_surv_model__num.col(cdist_sumofsquares_aldist_f_surv_model__time_idx).col(cdist_sumofsquares_aldist_f_surv_model__age_idx) += ((matrix<Type>)(fish_imm_f_surv_cdist_sumofsquares_aldist_f_surv_model_lgmatrix.matrix() * ((fish_imm_f_surv__cons.col(fish_imm__area_idx).col(fish_imm__age_idx) / avoid_zero_div(fish_imm__wgt.col(fish_imm__area_idx).col(fish_imm__age_idx)))).matrix())).vec();
                            }
                        }
                    }
                }
            }
        }
        if ( cdist_sumofsquares_aldist_f_surv_weight > (double)(0) ) {
            // g3l_catchdistribution_sumofsquares: Collect catch from f_surv/fish_mat for cdist_sumofsquares_aldist_f_surv;
            {
                auto area = fish_mat__area;

                auto fish_mat__area_idx = 0;

                for (auto age = fish_mat__minage; age <= fish_mat__maxage; age++) {
                    auto fish_mat__age_idx = age - fish_mat__minage + 1 - 1;

                    auto cdist_sumofsquares_aldist_f_surv_model__time_idx = intlookup_getdefault(cdist_sumofsquares_aldist_f_surv_model__times, (cur_year*100 + cur_step), -1) - 1;

                    if ( cdist_sumofsquares_aldist_f_surv_model__time_idx >= 0 ) {
                        if ( age >= cdist_sumofsquares_aldist_f_surv_model__minage && age <= cdist_sumofsquares_aldist_f_surv_model__maxage ) {
                            auto cdist_sumofsquares_aldist_f_surv_model__age_idx = age - cdist_sumofsquares_aldist_f_surv_model__minage + 1 - 1;

                            {
                                // Convert fish_mat_f_surv to num;
                                cdist_sumofsquares_aldist_f_surv_model__num.col(cdist_sumofsquares_aldist_f_surv_model__time_idx).col(cdist_sumofsquares_aldist_f_surv_model__age_idx) += ((matrix<Type>)(fish_mat_f_surv_cdist_sumofsquares_aldist_f_surv_model_lgmatrix.matrix() * ((fish_mat_f_surv__cons.col(fish_mat__area_idx).col(fish_mat__age_idx) / avoid_zero_div(fish_mat__wgt.col(fish_mat__area_idx).col(fish_mat__age_idx)))).matrix())).vec();
                            }
                        }
                    }
                }
            }
        }
        {
            // g3l_catchdistribution_sumofsquares: Compare cdist_sumofsquares_aldist_f_surv_model to cdist_sumofsquares_aldist_f_surv_obs;
            if ( cdist_sumofsquares_aldist_f_surv_weight > (double)(0) && ! cur_year_projection ) {
                auto cdist_sumofsquares_aldist_f_surv_model__time_idx = intlookup_getdefault(cdist_sumofsquares_aldist_f_surv_model__times, (cur_year*100 + cur_step), -1) - 1;

                if ( cdist_sumofsquares_aldist_f_surv_model__time_idx >= 0 ) {
                    for (auto age = cdist_sumofsquares_aldist_f_surv_model__minage; age <= cdist_sumofsquares_aldist_f_surv_model__maxage; age++) {
                        auto cdist_sumofsquares_aldist_f_surv_model__age_idx = age - cdist_sumofsquares_aldist_f_surv_model__minage + 1 - 1;

                        auto cdist_sumofsquares_aldist_f_surv_model__sstotal = avoid_zero_div((cdist_sumofsquares_aldist_f_surv_model__num.col(cdist_sumofsquares_aldist_f_surv_model__time_idx)).sum());

                        auto cdist_sumofsquares_aldist_f_surv_obs__time_idx = intlookup_getdefault(cdist_sumofsquares_aldist_f_surv_obs__times, (cur_year*100 + cur_step), -1) - 1;

                        if ( cdist_sumofsquares_aldist_f_surv_obs__time_idx >= 0 ) {
                            if ( age >= cdist_sumofsquares_aldist_f_surv_obs__minage && age <= cdist_sumofsquares_aldist_f_surv_obs__maxage ) {
                                auto cdist_sumofsquares_aldist_f_surv_obs__age_idx = age - cdist_sumofsquares_aldist_f_surv_obs__minage + 1 - 1;

                                auto cdist_sumofsquares_aldist_f_surv_obs__sstotal = avoid_zero_div((cdist_sumofsquares_aldist_f_surv_obs__num.col(cdist_sumofsquares_aldist_f_surv_obs__time_idx)).sum());

                                auto cur_cdist_nll = (((((cdist_sumofsquares_aldist_f_surv_model__num.col(cdist_sumofsquares_aldist_f_surv_model__time_idx).col(cdist_sumofsquares_aldist_f_surv_model__age_idx) / cdist_sumofsquares_aldist_f_surv_model__sstotal) - (cdist_sumofsquares_aldist_f_surv_obs__num.col(cdist_sumofsquares_aldist_f_surv_obs__time_idx).col(cdist_sumofsquares_aldist_f_surv_obs__age_idx) / cdist_sumofsquares_aldist_f_surv_obs__sstotal))).pow((double)(2)))).sum();

                                {
                                    nll += cdist_sumofsquares_aldist_f_surv_weight*cur_cdist_nll;
                                    nll_cdist_sumofsquares_aldist_f_surv__num(cur_time + 1 - 1) += cur_cdist_nll;
                                    nll_cdist_sumofsquares_aldist_f_surv__weight(cur_time + 1 - 1) = cdist_sumofsquares_aldist_f_surv_weight;
                                }
                            }
                        }
                    }
                }
            }
        }
        {
            // g3l_catchdistribution_sumofsquares: Start collecting cdist_sumofsquares_ldist_f_surv_model for this time point;
            {
                auto cdist_sumofsquares_ldist_f_surv_model__time_idx = intlookup_getdefault(cdist_sumofsquares_ldist_f_surv_model__times, (cur_year*100 + cur_step), -1) - 1;

                if ( cdist_sumofsquares_ldist_f_surv_model__time_idx >= 0 ) {
                    cdist_sumofsquares_ldist_f_surv_model__num.col(cdist_sumofsquares_ldist_f_surv_model__time_idx).setZero();
                }
            }
        }
        if ( cdist_sumofsquares_ldist_f_surv_weight > (double)(0) ) {
            // g3l_catchdistribution_sumofsquares: Collect catch from f_surv/fish_imm for cdist_sumofsquares_ldist_f_surv;
            {
                auto area = fish_imm__area;

                auto fish_imm__area_idx = 0;

                for (auto age = fish_imm__minage; age <= fish_imm__maxage; age++) {
                    auto fish_imm__age_idx = age - fish_imm__minage + 1 - 1;

                    auto cdist_sumofsquares_ldist_f_surv_model__time_idx = intlookup_getdefault(cdist_sumofsquares_ldist_f_surv_model__times, (cur_year*100 + cur_step), -1) - 1;

                    if ( cdist_sumofsquares_ldist_f_surv_model__time_idx >= 0 ) {
                        // Convert fish_imm_f_surv to num;
                        cdist_sumofsquares_ldist_f_surv_model__num.col(cdist_sumofsquares_ldist_f_surv_model__time_idx) += ((matrix<Type>)(fish_imm_f_surv_cdist_sumofsquares_ldist_f_surv_model_lgmatrix.matrix() * ((fish_imm_f_surv__cons.col(fish_imm__area_idx).col(fish_imm__age_idx) / avoid_zero_div(fish_imm__wgt.col(fish_imm__area_idx).col(fish_imm__age_idx)))).matrix())).vec();
                    }
                }
            }
        }
        if ( cdist_sumofsquares_ldist_f_surv_weight > (double)(0) ) {
            // g3l_catchdistribution_sumofsquares: Collect catch from f_surv/fish_mat for cdist_sumofsquares_ldist_f_surv;
            {
                auto area = fish_mat__area;

                auto fish_mat__area_idx = 0;

                for (auto age = fish_mat__minage; age <= fish_mat__maxage; age++) {
                    auto fish_mat__age_idx = age - fish_mat__minage + 1 - 1;

                    auto cdist_sumofsquares_ldist_f_surv_model__time_idx = intlookup_getdefault(cdist_sumofsquares_ldist_f_surv_model__times, (cur_year*100 + cur_step), -1) - 1;

                    if ( cdist_sumofsquares_ldist_f_surv_model__time_idx >= 0 ) {
                        // Convert fish_mat_f_surv to num;
                        cdist_sumofsquares_ldist_f_surv_model__num.col(cdist_sumofsquares_ldist_f_surv_model__time_idx) += ((matrix<Type>)(fish_mat_f_surv_cdist_sumofsquares_ldist_f_surv_model_lgmatrix.matrix() * ((fish_mat_f_surv__cons.col(fish_mat__area_idx).col(fish_mat__age_idx) / avoid_zero_div(fish_mat__wgt.col(fish_mat__area_idx).col(fish_mat__age_idx)))).matrix())).vec();
                    }
                }
            }
        }
        {
            // g3l_catchdistribution_sumofsquares: Compare cdist_sumofsquares_ldist_f_surv_model to cdist_sumofsquares_ldist_f_surv_obs;
            if ( cdist_sumofsquares_ldist_f_surv_weight > (double)(0) && ! cur_year_projection ) {
                auto cdist_sumofsquares_ldist_f_surv_model__time_idx = intlookup_getdefault(cdist_sumofsquares_ldist_f_surv_model__times, (cur_year*100 + cur_step), -1) - 1;

                if ( cdist_sumofsquares_ldist_f_surv_model__time_idx >= 0 ) {
                    auto cdist_sumofsquares_ldist_f_surv_model__sstotal = avoid_zero_div((cdist_sumofsquares_ldist_f_surv_model__num.col(cdist_sumofsquares_ldist_f_surv_model__time_idx)).sum());

                    auto cdist_sumofsquares_ldist_f_surv_obs__time_idx = intlookup_getdefault(cdist_sumofsquares_ldist_f_surv_obs__times, (cur_year*100 + cur_step), -1) - 1;

                    if ( cdist_sumofsquares_ldist_f_surv_obs__time_idx >= 0 ) {
                        auto cdist_sumofsquares_ldist_f_surv_obs__sstotal = avoid_zero_div((cdist_sumofsquares_ldist_f_surv_obs__num.col(cdist_sumofsquares_ldist_f_surv_obs__time_idx)).sum());

                        auto cur_cdist_nll = (((((cdist_sumofsquares_ldist_f_surv_model__num.col(cdist_sumofsquares_ldist_f_surv_model__time_idx) / cdist_sumofsquares_ldist_f_surv_model__sstotal) - (cdist_sumofsquares_ldist_f_surv_obs__num.col(cdist_sumofsquares_ldist_f_surv_obs__time_idx) / cdist_sumofsquares_ldist_f_surv_obs__sstotal))).pow((double)(2)))).sum();

                        {
                            nll += cdist_sumofsquares_ldist_f_surv_weight*cur_cdist_nll;
                            nll_cdist_sumofsquares_ldist_f_surv__num(cur_time + 1 - 1) += cur_cdist_nll;
                            nll_cdist_sumofsquares_ldist_f_surv__weight(cur_time + 1 - 1) = cdist_sumofsquares_ldist_f_surv_weight;
                        }
                    }
                }
            }
        }
        {
            // g3l_catchdistribution_sumofsquares: Start collecting cdist_sumofsquares_matp_f_surv_model for this time point;
            {
                auto cdist_sumofsquares_matp_f_surv_model__time_idx = intlookup_getdefault(cdist_sumofsquares_matp_f_surv_model__times, (cur_year*100 + cur_step), -1) - 1;

                if ( cdist_sumofsquares_matp_f_surv_model__time_idx >= 0 ) {
                    for (auto cdist_sumofsquares_matp_f_surv_model__stock_idx = 0; cdist_sumofsquares_matp_f_surv_model__stock_idx <= 1; cdist_sumofsquares_matp_f_surv_model__stock_idx++) cdist_sumofsquares_matp_f_surv_model__num.col(cdist_sumofsquares_matp_f_surv_model__time_idx).col(cdist_sumofsquares_matp_f_surv_model__stock_idx).setZero();
                }
            }
        }
        if ( cdist_sumofsquares_matp_f_surv_weight > (double)(0) ) {
            // g3l_catchdistribution_sumofsquares: Collect catch from f_surv/fish_imm for cdist_sumofsquares_matp_f_surv;
            {
                auto area = fish_imm__area;

                auto fish_imm__area_idx = 0;

                for (auto age = fish_imm__minage; age <= fish_imm__maxage; age++) {
                    auto fish_imm__age_idx = age - fish_imm__minage + 1 - 1;

                    auto cdist_sumofsquares_matp_f_surv_model__time_idx = intlookup_getdefault(cdist_sumofsquares_matp_f_surv_model__times, (cur_year*100 + cur_step), -1) - 1;

                    if ( cdist_sumofsquares_matp_f_surv_model__time_idx >= 0 ) {
                        auto cdist_sumofsquares_matp_f_surv_model__stock_idx = 0;

                        if ( cdist_sumofsquares_matp_f_surv_model__stock_idx >= 0 ) {
                            // Convert fish_imm_f_surv to num;
                            cdist_sumofsquares_matp_f_surv_model__num.col(cdist_sumofsquares_matp_f_surv_model__time_idx).col(cdist_sumofsquares_matp_f_surv_model__stock_idx) += ((matrix<Type>)(fish_imm_f_surv_cdist_sumofsquares_matp_f_surv_model_lgmatrix.matrix() * ((fish_imm_f_surv__cons.col(fish_imm__area_idx).col(fish_imm__age_idx) / avoid_zero_div(fish_imm__wgt.col(fish_imm__area_idx).col(fish_imm__age_idx)))).matrix())).vec();
                        }
                    }
                }
            }
        }
        if ( cdist_sumofsquares_matp_f_surv_weight > (double)(0) ) {
            // g3l_catchdistribution_sumofsquares: Collect catch from f_surv/fish_mat for cdist_sumofsquares_matp_f_surv;
            {
                auto area = fish_mat__area;

                auto fish_mat__area_idx = 0;

                for (auto age = fish_mat__minage; age <= fish_mat__maxage; age++) {
                    auto fish_mat__age_idx = age - fish_mat__minage + 1 - 1;

                    auto cdist_sumofsquares_matp_f_surv_model__time_idx = intlookup_getdefault(cdist_sumofsquares_matp_f_surv_model__times, (cur_year*100 + cur_step), -1) - 1;

                    if ( cdist_sumofsquares_matp_f_surv_model__time_idx >= 0 ) {
                        auto cdist_sumofsquares_matp_f_surv_model__stock_idx = 1;

                        if ( cdist_sumofsquares_matp_f_surv_model__stock_idx >= 0 ) {
                            // Convert fish_mat_f_surv to num;
                            cdist_sumofsquares_matp_f_surv_model__num.col(cdist_sumofsquares_matp_f_surv_model__time_idx).col(cdist_sumofsquares_matp_f_surv_model__stock_idx) += ((matrix<Type>)(fish_mat_f_surv_cdist_sumofsquares_matp_f_surv_model_lgmatrix.matrix() * ((fish_mat_f_surv__cons.col(fish_mat__area_idx).col(fish_mat__age_idx) / avoid_zero_div(fish_mat__wgt.col(fish_mat__area_idx).col(fish_mat__age_idx)))).matrix())).vec();
                        }
                    }
                }
            }
        }
        {
            // g3l_catchdistribution_sumofsquares: Compare cdist_sumofsquares_matp_f_surv_model to cdist_sumofsquares_matp_f_surv_obs;
            if ( cdist_sumofsquares_matp_f_surv_weight > (double)(0) && ! cur_year_projection ) {
                auto cdist_sumofsquares_matp_f_surv_model__time_idx = intlookup_getdefault(cdist_sumofsquares_matp_f_surv_model__times, (cur_year*100 + cur_step), -1) - 1;

                if ( cdist_sumofsquares_matp_f_surv_model__time_idx >= 0 ) {
                    for (auto cdist_sumofsquares_matp_f_surv_model__stock_idx = 0; cdist_sumofsquares_matp_f_surv_model__stock_idx <= 1; cdist_sumofsquares_matp_f_surv_model__stock_idx++) {
                        auto cdist_sumofsquares_matp_f_surv_model__sstotal = avoid_zero_div((cdist_sumofsquares_matp_f_surv_model__num.col(cdist_sumofsquares_matp_f_surv_model__time_idx)).sum());

                        auto cdist_sumofsquares_matp_f_surv_obs__time_idx = intlookup_getdefault(cdist_sumofsquares_matp_f_surv_obs__times, (cur_year*100 + cur_step), -1) - 1;

                        if ( cdist_sumofsquares_matp_f_surv_obs__time_idx >= 0 ) {
                            auto cdist_sumofsquares_matp_f_surv_obs__stock_idx = cdist_sumofsquares_matp_f_surv_model__stock_idx;

                            if ( cdist_sumofsquares_matp_f_surv_obs__stock_idx >= 0 ) {
                                auto cdist_sumofsquares_matp_f_surv_obs__sstotal = avoid_zero_div((cdist_sumofsquares_matp_f_surv_obs__num.col(cdist_sumofsquares_matp_f_surv_obs__time_idx)).sum());

                                auto cur_cdist_nll = (((((cdist_sumofsquares_matp_f_surv_model__num.col(cdist_sumofsquares_matp_f_surv_model__time_idx).col(cdist_sumofsquares_matp_f_surv_model__stock_idx) / cdist_sumofsquares_matp_f_surv_model__sstotal) - (cdist_sumofsquares_matp_f_surv_obs__num.col(cdist_sumofsquares_matp_f_surv_obs__time_idx).col(cdist_sumofsquares_matp_f_surv_obs__stock_idx) / cdist_sumofsquares_matp_f_surv_obs__sstotal))).pow((double)(2)))).sum();

                                {
                                    nll += cdist_sumofsquares_matp_f_surv_weight*cur_cdist_nll;
                                    nll_cdist_sumofsquares_matp_f_surv__num(cur_time + 1 - 1) += cur_cdist_nll;
                                    nll_cdist_sumofsquares_matp_f_surv__weight(cur_time + 1 - 1) = cdist_sumofsquares_matp_f_surv_weight;
                                }
                            }
                        }
                    }
                }
            }
        }
        {
            // Reset understocking total;
            g3l_understocking_total = (double)(0);
        }
        {
            // g3l_understocking for fish_imm;
            // Add understocking from fish_imm as biomass to nll;
            g3l_understocking_total += fish_imm__overconsumption;
        }
        {
            // g3l_understocking for fish_mat;
            // Add understocking from fish_mat as biomass to nll;
            g3l_understocking_total += fish_mat__overconsumption;
        }
        {
            // g3l_understocking: Combine and add to nll;
            g3l_understocking_total = pow(g3l_understocking_total, (Type)(double)(2));
            if ( ! cur_year_projection ) {
                nll += (double)(1e+08)*g3l_understocking_total;
                nll_understocking__wgt(cur_time + 1 - 1) += g3l_understocking_total;
                nll_understocking__weight(cur_time + 1 - 1) = (double)(1e+08);
            }
        }
        if ( report_detail == 1 ) {
            detail_fish_imm__predby_f_surv.col(cur_time + 1 - 1) = as_numeric_arr(fish_imm__predby_f_surv);
        }
        if ( report_detail == 1 ) {
            detail_fish_imm__renewalnum.col(cur_time + 1 - 1) = as_numeric_arr(fish_imm__renewalnum);
        }
        if ( report_detail == 1 ) {
            detail_fish_imm_f_surv__cons.col(cur_time + 1 - 1) = as_numeric_arr(fish_imm_f_surv__cons);
        }
        if ( report_detail == 1 ) {
            detail_fish_imm_f_surv__suit.col(cur_time + 1 - 1) = as_numeric_arr(fish_imm_f_surv__suit);
        }
        if ( report_detail == 1 ) {
            detail_fish_mat__predby_f_surv.col(cur_time + 1 - 1) = as_numeric_arr(fish_mat__predby_f_surv);
        }
        if ( report_detail == 1 ) {
            detail_fish_mat_f_surv__cons.col(cur_time + 1 - 1) = as_numeric_arr(fish_mat_f_surv__cons);
        }
        if ( report_detail == 1 ) {
            detail_fish_mat_f_surv__suit.col(cur_time + 1 - 1) = as_numeric_arr(fish_mat_f_surv__suit);
        }
        if ( cur_step_final ) {
            auto fish_imm_movement__area_idx = 0;

            {
                // g3a_age for fish_imm;
                {
                    auto area = fish_imm__area;

                    auto fish_imm__area_idx = 0;

                    for (auto age = fish_imm__maxage; age >= fish_imm__minage; age--) {
                        auto fish_imm__age_idx = age - fish_imm__minage + 1 - 1;

                        {
                            // Check stock has remained finite for this step;
                            if (age == fish_imm__maxage) {
                                // Move oldest fish_imm into fish_imm_movement;
                                fish_imm_movement__transitioning_num.col(fish_imm_movement__area_idx).col(0) = fish_imm__num.col(fish_imm__area_idx).col(fish_imm__age_idx);
                                fish_imm_movement__transitioning_wgt.col(fish_imm_movement__area_idx).col(0) = fish_imm__wgt.col(fish_imm__area_idx).col(fish_imm__age_idx);
                                fish_imm__num.col(fish_imm__area_idx).col(fish_imm__age_idx) = fish_imm__num.col(fish_imm__area_idx).col(fish_imm__age_idx - 1);
                                fish_imm__wgt.col(fish_imm__area_idx).col(fish_imm__age_idx) = fish_imm__wgt.col(fish_imm__area_idx).col(fish_imm__age_idx - 1);
                            } else {
                                if (age == fish_imm__minage) {
                                    // Empty youngest fish_imm age-group;
                                    fish_imm__num.col(fish_imm__area_idx).col(fish_imm__age_idx).setZero();
                                } else {
                                    // Move fish_imm age-group to next one up;
                                    fish_imm__num.col(fish_imm__area_idx).col(fish_imm__age_idx) = fish_imm__num.col(fish_imm__area_idx).col(fish_imm__age_idx - 1);
                                    fish_imm__wgt.col(fish_imm__area_idx).col(fish_imm__age_idx) = fish_imm__wgt.col(fish_imm__area_idx).col(fish_imm__age_idx - 1);
                                }
                            }
                        }
                    }
                }
            }
        }
        if ( cur_step_final ) {
            // g3a_age for fish_mat;
            {
                auto area = fish_mat__area;

                auto fish_mat__area_idx = 0;

                for (auto age = fish_mat__maxage; age >= fish_mat__minage; age--) {
                    auto fish_mat__age_idx = age - fish_mat__minage + 1 - 1;

                    {
                        // Check stock has remained finite for this step;
                        if (age == fish_mat__maxage) {
                            // Oldest fish_mat is a plus-group, combine with younger individuals;
                            // Add result to fish_mat;
                            fish_mat__wgt.col(fish_mat__area_idx).col(fish_mat__age_idx) = ratio_add_pop(fish_mat__wgt.col(fish_mat__area_idx).col(fish_mat__age_idx), fish_mat__num.col(fish_mat__area_idx).col(fish_mat__age_idx), fish_mat__wgt.col(fish_mat__area_idx).col(fish_mat__age_idx - 1), fish_mat__num.col(fish_mat__area_idx).col(fish_mat__age_idx - 1));
                            fish_mat__num.col(fish_mat__area_idx).col(fish_mat__age_idx) += fish_mat__num.col(fish_mat__area_idx).col(fish_mat__age_idx - 1);
                        } else {
                            if (age == fish_mat__minage) {
                                // Empty youngest fish_mat age-group;
                                fish_mat__num.col(fish_mat__area_idx).col(fish_mat__age_idx).setZero();
                            } else {
                                // Move fish_mat age-group to next one up;
                                fish_mat__num.col(fish_mat__area_idx).col(fish_mat__age_idx) = fish_mat__num.col(fish_mat__area_idx).col(fish_mat__age_idx - 1);
                                fish_mat__wgt.col(fish_mat__area_idx).col(fish_mat__age_idx) = fish_mat__wgt.col(fish_mat__area_idx).col(fish_mat__age_idx - 1);
                            }
                        }
                    }
                }
            }
        }
        {
            // Move fish_imm_movement to fish_mat;
            {
                auto area = fish_mat__area;

                auto fish_mat__area_idx = 0;

                for (auto age = fish_mat__minage; age <= fish_mat__maxage; age++) if ( area == fish_imm_movement__area ) {
                    auto fish_mat__age_idx = age - fish_mat__minage + 1 - 1;

                    {
                        auto fish_imm_movement__area_idx = 0;

                        if ( age >= fish_imm_movement__minage && age <= fish_imm_movement__maxage ) {
                            if ( cur_step_final ) {
                                auto fish_imm_movement__age_idx = age - fish_imm_movement__minage + 1 - 1;

                                {
                                    // Add result to fish_mat;
                                    fish_mat__wgt.col(fish_mat__area_idx).col(fish_mat__age_idx) = ratio_add_pop(fish_mat__wgt.col(fish_mat__area_idx).col(fish_mat__age_idx), fish_mat__num.col(fish_mat__area_idx).col(fish_mat__age_idx), fish_imm_movement__transitioning_wgt.col(fish_imm_movement__area_idx).col(fish_imm_movement__age_idx), fish_imm_movement__transitioning_num.col(fish_imm_movement__area_idx).col(fish_imm_movement__age_idx));
                                    fish_mat__num.col(fish_mat__area_idx).col(fish_mat__age_idx) += fish_imm_movement__transitioning_num.col(fish_imm_movement__area_idx).col(fish_imm_movement__age_idx);
                                }
                            }
                        }
                    }
                }
            }
        }
    }
}
